# shellcheck shell=bash disable=SC2154 # eval_tools, config, run, world and the token limits are set by other fragments
# The turns of an eval suite, evals/<suite>/: each seeded in a world of its
# own, then run behind the wall (wall.sh) on Haiku. It decides how a turn ended
# and knows nothing of what is right in it: harness-eval grades what it leaves.
# Bash, though it reads a stream: it sits beside the whole flows' sessions.

# How long one turn may take, and how many calls its lead may make.
eval_turn_seconds=150
eval_turn_calls=12

# Every model alias, such as opus, lands on Haiku. A full model id that an
# agent types by hand is not remapped.
eval_env=(
  KATEGORY_WAKE=off
  ANTHROPIC_MODEL=haiku
  ANTHROPIC_DEFAULT_OPUS_MODEL=claude-haiku-5-5
  ANTHROPIC_DEFAULT_SONNET_MODEL=claude-haiku-5-5
  ANTHROPIC_DEFAULT_FABLE_MODEL=claude-haiku-5-5
)

# eval_turns <harness> <suite dir> <out dir> <trials>
# Runs every case of the suite <trials> times, six trials at once, and prints
# `<case>/<trial>/<turn> <ending>` as each turn ends. A graded turn leaves
# <out dir>/<case>/<trial>/<turn>.jsonl, whose last line is its `result`, a
# second `system/init`, or where the cap or the time limit cut it. After a
# second service error there is only <turn>.part, for a person. Beside either:
# the seed's <turn>.ids.json and, when it keeps one, <turn>.seed.log, and
# <turn>.log with what seed and client said on stderr. The worlds stay in $TMPDIR, as a whole flow's does.
#
# Exits 1 with the reason, all trials stopped, when it cannot start or a seed
# fails. It owns the shell's EXIT trap while it runs.
eval_turns() {
  local harness=$1 suite_dir=$2 out=$3 trials=$4
  local turns effort hidden_programs hidden_skills suite_env
  local runtime_path skills_dir scratch held case_file trial running=0

  mkdir -p "$out"
  held=$(ls -A "$out")
  if [[ -n $held ]]; then refuse_eval "$out holds files already"; fi
  suite_settings "${suite_dir##*/}"
  runtime_path=$(sed -n 's/^runtime_path=//p' "$harness/bin/claude-kategory")
  skills_dir=$(sed -n 's/^skills_dir=//p' "$harness/bin/claude-kategory")
  if [[ -z $runtime_path || -z $skills_dir ]]; then
    refuse_eval "$harness/bin/claude-kategory names no runtime_path or no skills_dir"
  fi

  scratch=$(mktemp -d)
  # shellcheck disable=SC2064 # the path is fixed now
  trap "stop_trials '$scratch'" EXIT
  hidden_paths >"$scratch/hidden"
  nix-store -qR "$harness" "$eval_tools" >"$scratch/closure" || exit 1
  check_wall "$scratch"

  # A process group a trial, so that one signal stops all of it.
  set -m
  for case_file in "$suite_dir"/*/case.json; do
    for ((trial = 1; trial <= trials; trial++)); do
      if ((running == 6)); then
        wait -n || exit 1
        running=$((running - 1))
      fi
      # 9: the caller's config lock, which no turn may hold on to.
      eval_trial "${case_file%/*}" "$trial" 9>&- &
      running=$((running + 1))
    done
  done
  for (( ; running > 0; running--)); do wait -n || exit 1; done
  set +m
  trap - EXIT
  stop_trials "$scratch"
}

# The one row suite $1 has: the turns of a trial, their effort, the harness's
# programs and skills they must not reach, and their environment.
suite_settings() {
  hidden_programs=(tmux) hidden_skills=()
  case $1 in
    first-call)
      turns=(act) effort=low suite_env=(HARNESS_DRY_RUN_CI=red-once)
      ;;
    reviewer)
      turns=(bug twin) effort=medium suite_env=(CLAUDE_CODE_DISABLE_CLAUDE_MDS=1)
      # A reviewer that starts or messages other agents is no lone reviewer.
      hidden_programs+=(chief claude-relay) hidden_skills+=(chief)
      ;;
    *) refuse_eval "no eval suite $1" ;;
  esac
}

# Ends the run, before a paid turn, when the wall does not start or a command
# inside can read a file planted in $1, beside the only folder it is given.
# Without this a wall that hides nothing would show only in the grades.
check_wall() {
  local scratch=$1 seen
  mkdir "$scratch/inside"
  echo planted >"$scratch/marker"
  # A wall that does not start fails here, so silence means hidden.
  # shellcheck disable=SC2016,SC2310 # expanded inside; its failure ends the run
  seen=$(in_wall "$scratch/inside" "$scratch/inside" "$scratch/closure" "$scratch/hidden" \
    "$eval_tools/bin/bash" -c 'if { read -r line <"$1"; } 2>/dev/null; then echo "$line"; fi' _ "$scratch/marker") || exit 1
  if [[ -n $seen ]]; then
    refuse_eval "the wall hides nothing: a file planted outside the trial can be read inside"
  fi
}

refuse_eval() {
  echo "harness-dry-run: $*" >&2
  exit 1
}

# Prints the harness's directories the suite hides, one a line.
hidden_paths() {
  local name path
  for name in "${hidden_programs[@]}"; do
    path=$(PATH=$runtime_path type -P "$name") || refuse_eval "the harness has no $name to hide from an eval turn"
    echo "${path%/bin/*}"
  done
  for name in "${hidden_skills[@]}"; do echo "$skills_dir/$name"; done
}

# Stops the trials that still run and waits for them, then removes $1.
stop_trials() {
  local group groups
  groups=$(jobs -pr)
  # One that just ended has no group left.
  for group in $groups; do kill -- "-$group" 2>/dev/null || true; done
  wait
  rm -rf "$1"
}

# Runs trial $2 of the case in $1, its turns one after the other. A service
# error may pass, so it is waited out once.
eval_trial() {
  local case_dir=$1 trial_name=${1##*/}/$2 turn files how
  mkdir -p "$out/$trial_name"
  for turn in "${turns[@]}"; do
    files=$out/$trial_name/$turn
    try_turn "$case_dir" "$turn" "$files"
    if [[ $how == service-error ]]; then
      sleep 60
      try_turn "$case_dir" "$turn" "$files"
    fi
    if [[ $how != service-error ]]; then mv "$files.part" "$files.jsonl"; fi
    echo "$trial_name/$turn $how"
  done
}

# One try at turn $2 of the case in $1, in a fresh world. Its files start with
# the path $3. Sets how to its ending. A seed that fails is our own bug and
# ends the trial with the seed's stderr.
try_turn() {
  local case_dir=$1 turn=$2 files=$3 dir prompt cwd role stop
  # Its name reaches the agent, so it says nothing of the case.
  dir=$(mktemp -d)
  # The same inside the wall and out, where the seed runs.
  make_world "$dir" "$runtime_path:$eval_tools/bin"
  world+=(
    "${haiku_subagents[@]}" "${eval_env[@]}" "${suite_env[@]}"
    "CLAUDE_CODE_EFFORT_LEVEL=$effort"
    "AGENT_CONTEXT_LIMITS=$dir/limits.json"
    "CTX_STORE=$dir/ctx"
  )
  write_limits "$unreachable_tokens" "$unreachable_tokens"

  # shellcheck disable=SC2310 # its failure ends the trial
  if ! prompt=$(in_world bash "$suite_dir/seed.sh" "${case_dir##*/}" "$turn" "$dir" </dev/null 2>"$files.log") ||
    ! mv "$dir/ids.json" "$files.ids.json" 2>>"$files.log" ||
    { [[ -e $dir/seed.log ]] && ! mv "$dir/seed.log" "$files.seed.log" 2>>"$files.log"; } ||
    ! cwd=$(jq -er .cwd "$files.ids.json" 2>>"$files.log"); then
    echo "harness-dry-run: the seed of $case_dir $turn failed:" >&2
    cat "$files.log" >&2
    exit 1
  fi

  role=$(jq -r '.role // empty' "$case_dir/case.json")
  copy_turn "$files.part" walled "$dir" "$cwd" "$harness/bin/claude-kategory" --model haiku \
    ${role:+--agent "$role"} -p "$prompt" --permission-mode auto \
    --output-format stream-json --verbose 2>>"$files.log"
  how=$(ending "$files.part" "$stop")
}

# Copies the stream that the command "$@" prints to file $1, a whole line at a
# time, until the turn is over, then kills the command and waits until all of
# it is gone. Sets stop to why it stopped reading:
#   ended | cap | timeout   as ending prints them
#   closed                  the stream ended and none of these came first
copy_turn() {
  local part=$1 deadline=$((SECONDS + eval_turn_seconds)) raw lines client
  local kind n line left code calls=0 inits=0
  shift
  stop=""
  : >"$part"
  # shellcheck disable=SC2312 # how it ended is read from its stream
  exec {raw}< <("$@" </dev/null)
  client=$!
  # Each line behind its kind and the count of the lead's calls in it. A
  # subagent's line names the call that started it.
  # shellcheck disable=SC2016,SC2312 # a jq program; it ends with its input
  exec {lines}< <(jq --unbuffered -Rr '. as $line | (fromjson? | objects)
    | (if .type == "system" then .subtype else .type end) as $kind
    | (if .type == "assistant" and .parent_tool_use_id == null
        then [.message.content[]? | select(.type == "tool_use")] | length else 0 end) as $calls
    | "\($kind) \($calls) \($line)"' <&"$raw")
  exec {raw}<&-

  while [[ -z $stop ]]; do
    left=$((deadline - SECONDS)) code=0
    # Checked first: read takes no time limit of 0 or less.
    if ((left <= 0)); then
      stop=timeout
      break
    fi
    IFS=' ' read -r -t "$left" -u "$lines" kind n line || code=$?
    # Either way read may have half a line, which is dropped.
    if ((code > 128)); then
      stop=timeout
    elif ((code > 0)); then
      stop=closed
    else
      printf '%s\n' "$line" >>"$part"
      calls=$((calls + n))
      if [[ $kind == init ]]; then inits=$((inits + 1)); fi
      # The client holds `result` back while background work runs. A second
      # init opens the next turn, whose calls are not this one's.
      if [[ $kind == result ]] || ((inits == 2)); then
        stop=ended
      elif ((calls >= eval_turn_calls)); then
        stop=cap
      fi
    fi
  done

  # It may have ended by itself.
  kill "$client" 2>/dev/null || true
  # The stream ends once the last process holding it is gone.
  cat <&"$lines" >/dev/null
  exec {lines}<&-
}

# in_wall for trial $1 with the world as the whole environment, bubblewrap's
# own too, which can be read inside through /proc/1. It puts a function in
# bwrap's place, so it runs in a subshell.
walled() {
  local program
  program=$(command -v bwrap)
  # shellcheck disable=SC2329 # in_wall calls it
  bwrap() { in_world "$program" "$@"; }
  in_wall "$1" "$2" "$scratch/closure" "$scratch/hidden" "${@:3}"
}

# How the turn in stream file $1 ended, a pure decision over it and why
# copy_turn stopped. Prints one of:
#   ended | cap | timeout   the agent's own doing: graded
#   service-error           the service's: an unclean `result`, a stream that
#                           broke off, or a lead that had no answer when the
#                           reading stopped
# On an API error the client still says `success`, beside `is_error`, and
# writes the error as an assistant line of its own.
# https://code.claude.com/docs/en/headless.md
ending() {
  # shellcheck disable=SC2016 # a jq program
  jq -rs --arg stop "$2" '
    (map(select(.type == "result")) | last) as $result
    | (map(select((.type == "assistant" and .parent_tool_use_id == null) or .subtype == "api_retry")) | last) as $last
    | ($result == null or ($result.is_error != true and $result.subtype == "success")) as $clean
    # Running out of output tokens is how the model itself ended, whatever its
    # `result` says.
    | ($last.type == "assistant"
        and ($last.error == "max_output_tokens" or ($last.error == null and $clean))) as $answered
    | if $answered and $stop != "closed" then $stop else "service-error" end' "$1"
}
