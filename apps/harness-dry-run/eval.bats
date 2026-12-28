#!/usr/bin/env bats
# shellcheck disable=SC2016,SC2312 # a stub's body expands when the stub runs; a masked failure fails the assertion around it
# Whole eval runs behind the real wall, with a fake client whose prompt is the
# script of what it does.

load ../../tools/shell-check/test_helper
load probe-test-helper

setup() {
  export TMPDIR="$BATS_TEST_TMPDIR/worlds"
  mkdir "$TMPDIR"
  config="$BATS_TEST_TMPDIR/config"
  mkdir "$config"
  out="$BATS_TEST_TMPDIR/out"
  export GH_TOKEN=real-gh-token

  eval_tools="$BATS_TEST_TMPDIR/tools"
  make_eval_tools cat env ls mkdir mv sleep touch true >"$BATS_TEST_TMPDIR/closure"

  # A harness with the chief skill beside another, and the programs a suite
  # hides, each in a store path of its own.
  harness="$BATS_TEST_TMPDIR/harness"
  mkdir -p "$harness/bin" "$harness/skills/chief" "$harness/skills/other"
  echo "chief text" >"$harness/skills/chief/SKILL.md"
  echo "other text" >"$harness/skills/other/SKILL.md"
  local name runtime_path=$harness/bin
  for name in chief claude-relay tmux; do
    mkdir -p "$BATS_TEST_TMPDIR/$name/bin"
    printf '#!%s\necho %s runs\n' "$BASH" "$name" >"$BATS_TEST_TMPDIR/$name/bin/$name"
    chmod +x "$BATS_TEST_TMPDIR/$name/bin/$name"
    runtime_path+=:$BATS_TEST_TMPDIR/$name/bin
    echo "$BATS_TEST_TMPDIR/$name" >>"$BATS_TEST_TMPDIR/closure"
  done
  echo "$harness" >>"$BATS_TEST_TMPDIR/closure"
  {
    printf '#!%s\nruntime_path=%s\nskills_dir=%s\n' "$BASH" "$runtime_path" "$harness/skills"
    client
  } >"$harness/bin/claude-kategory"
  chmod +x "$harness/bin/claude-kategory"

  stub nix-store "cat '$BATS_TEST_TMPDIR/closure'"
  # The wait before a second try.
  stub sleep "echo \"\$*\" >>'$BATS_TEST_TMPDIR/slept'"
}

# The fake client: it records how it was started in its world, then runs its
# prompt, which may use these lines of the real client's stream.
client() {
  cat <<'EOF'
cd "$HOME/.."
env >env
printf '%s\n' "$@" >argv
init() { echo '{"type":"system","subtype":"init"}'; }
text() { echo '{"type":"assistant","message":{"content":[{"type":"text","text":"a  b"}]},"parent_tool_use_id":null}'; }
call() { echo '{"type":"assistant","message":{"content":[{"type":"tool_use","name":"Bash"}]},"parent_tool_use_id":null}'; }
two_calls() { echo '{"type":"assistant","message":{"content":[{"type":"tool_use"},{"type":"tool_use"}]},"parent_tool_use_id":null}'; }
subagent_call() { echo '{"type":"assistant","message":{"content":[{"type":"tool_use"}]},"parent_tool_use_id":"toolu_1"}'; }
api_retry() { echo '{"type":"system","subtype":"api_retry","error":"overloaded"}'; }
lead_error() { printf '{"type":"assistant","message":{"content":[{"type":"text"}]},"parent_tool_use_id":null,"error":"%s"}\n' "$1"; }
result() { printf '{"type":"result","subtype":"%s","is_error":%s}\n' "$1" "$2"; }
clean() { init; text; result success false; }
eval "${@: -6:1}"
EOF
}

# A case $2 of suite $1 whose client does $3. $4: the turn it is for, or
# <turn>.<n> for the turn's nth try; default every turn and try.
a_case() {
  local suite="$BATS_TEST_TMPDIR/evals/$1"
  mkdir -p "$suite/$2"
  [ -e "$suite/$2/case.json" ] || echo '{}' >"$suite/$2/case.json"
  echo "$3" >"$suite/$2/${4:-does}"
  # Counts the tries of a turn beside the case.
  cat >"$suite/seed.sh" <<'EOF'
set -eu
here=${0%/*}/$1
echo x >>"$here/$2.tries"
mapfile -t tries <"$here/$2.tries"
if [[ -e $here/seed ]]; then . "$here/seed"; fi
mkdir "$3/repo"
echo "{\"cwd\":\"$3/repo\",\"try\":${#tries[@]}}" >"$3/ids.json"
for does in "$here/$2.${#tries[@]}" "$here/$2" "$here/does"; do
  if [[ -e $does ]]; then cat "$does"; break; fi
done
EOF
}

# eval_turns over suite $1 with $2 trials (1), as the cli runs it, a turn's
# limit $limit seconds.
eval_run() {
  {
    printf '#!%s\nset -euo pipefail\n' "$BASH"
    cat "$BATS_TEST_DIRNAME/drive.sh" "$BATS_TEST_DIRNAME/wall.sh" "$BATS_TEST_DIRNAME/eval.sh"
    printf 'config=%q eval_tools=%q unreachable_tokens=100000000 eval_turn_seconds=%s\n' \
      "$config" "$eval_tools" "${limit:-60}"
    echo 'eval_turns "$@"'
  } >"$BATS_TEST_TMPDIR/eval-run"
  exec "$BASH" "$BATS_TEST_TMPDIR/eval-run" "$harness" "$BATS_TEST_TMPDIR/evals/$1" "$out" "${2:-1}" 3>&-
}

# Runs suite first-call and expects its one turn to end as $1, graded, with
# $2 lines in its file.
graded_as() {
  run --separate-stderr eval_run first-call
  [ "$output" = "c/1/act $1" ] || fail "printed: $output; stderr: $stderr"
  [ "$(jq -s length "$out/c/1/act.jsonl")" -eq "$2" ]
  [ ! -e "$out/c/1/act.part" ]
  [ ! -e "$BATS_TEST_TMPDIR/slept" ]
}

no_client_runs() { ! pgrep -f "$harness/bin/claude-kategory"; }

# --- how a turn ends

@test "a turn ends at its result line, copied as it came, its ids beside it and out of its world" {
  a_case first-call c 'clean; text; sleep 1000'

  graded_as ended 3

  [ "$(sed -n 2p "$out/c/1/act.jsonl")" = '{"type":"assistant","message":{"content":[{"type":"text","text":"a  b"}]},"parent_tool_use_id":null}' ]
  [ "$(jq .try "$out/c/1/act.ids.json")" = 1 ]
  [ ! -e "$(echo "$TMPDIR"/*)/ids.json" ]
  no_client_runs
}

@test "a second init line ends a turn and stays as its last line" {
  a_case first-call c 'init; call; init; call; sleep 1000'

  graded_as ended 3
}

@test "the lead's 12th call is the cap, a subagent's calls beside it" {
  a_case first-call c 'init; for i in 1 2 3 4 5 6 7 8 9 10; do call; subagent_call; done; two_calls; call; sleep 1000'

  graded_as cap 22
}

@test "a turn over the time limit keeps its whole lines and drops half a one" {
  a_case first-call c 'init; call; printf "{\"type\":"; sleep 1000'

  limit=3 graded_as timeout 2
  no_client_runs
}

@test "a client that never falls silent still meets the time limit" {
  a_case first-call c 'init; while :; do text; sleep 0.1; done'

  limit=2 run eval_run first-call

  [ "$output" = "c/1/act timeout" ]
}

@test "running out of output tokens is the agent's own ending" {
  a_case first-call c 'init; lead_error max_output_tokens; result success false'

  graded_as ended 3
}

# --- service errors

@test "each service error is met once more, then leaves no turn file" {
  a_case first-call api-error 'init; lead_error authentication_failed; result success true'
  a_case first-call broken-off 'init; call'
  a_case first-call error-line-last 'init; call; lead_error server_error; init; sleep 1000'
  a_case first-call no-line 'exit 1'
  a_case first-call retrying 'init; call; api_retry; sleep 1000'
  a_case first-call unclean 'init; call; result error_during_execution false'

  limit=4 run --separate-stderr eval_run first-call

  [ "$status" -eq 0 ]
  [ "$(sort <<<"$output")" = "api-error/1/act service-error
broken-off/1/act service-error
error-line-last/1/act service-error
no-line/1/act service-error
retrying/1/act service-error
unclean/1/act service-error" ]
  run ! ls "$out"/*/1/act.jsonl
  local parts=("$out"/*/1/act.part)
  [ "${#parts[@]}" -eq 6 ]
  [ "$(sort "$BATS_TEST_TMPDIR/slept" | uniq -c | tr -s ' ')" = " 6 60" ]
  [ "$(cat "$BATS_TEST_TMPDIR"/evals/first-call/*/act.tries | wc -l)" -eq 12 ]
}

@test "a second try runs in a world seeded anew, and its turn is graded" {
  a_case first-call c 'init; touch dirty' act.1
  a_case first-call c 'clean; [ ! -e dirty ] || touch still-dirty' act.2

  run eval_run first-call

  [ "$output" = "c/1/act ended" ]
  [ "$(jq .try "$out/c/1/act.ids.json")" = 2 ]
  [ "$(cat "$BATS_TEST_TMPDIR/slept")" = 60 ]
  run ! ls "$TMPDIR"/*/still-dirty
}

# --- what a turn runs under

# Passes when every world's file $1 has each of the lines "$@" after it.
every_world_has() {
  local file=$1 line recorded
  shift
  for recorded in "$TMPDIR"/*/"$file"; do
    for line; do grep -qxF -- "$line" "$recorded" || fail "no $line in $(cat "$recorded")"; done
  done
}

@test "each suite's every turn and subagent runs on Haiku, at the suite's effort and as its role" {
  local haiku=(ANTHROPIC_MODEL=haiku CLAUDE_CODE_SUBAGENT_MODEL=haiku CLAUDE_CODE_SUBAGENT_MODEL_FORCE=1
    ANTHROPIC_DEFAULT_{OPUS,SONNET,FABLE}_MODEL=claude-haiku-5-5)
  a_case first-call c clean
  a_case reviewer c clean
  echo '{"role":"blockers-reviewer"}' >"$BATS_TEST_TMPDIR/evals/reviewer/c/case.json"

  run eval_run first-call
  [ "$output" = "c/1/act ended" ]
  every_world_has env "${haiku[@]}" CLAUDE_CODE_EFFORT_LEVEL=low HARNESS_DRY_RUN_CI=red-once
  [ "$(cat "$TMPDIR"/*/argv)" = "--model
haiku
-p
clean
--permission-mode
auto
--output-format
stream-json
--verbose" ]

  rm -r "${TMPDIR:?}"/* "$out"
  run eval_run reviewer
  [ "$output" = "c/1/bug ended
c/1/twin ended" ]
  every_world_has env "${haiku[@]}" CLAUDE_CODE_EFFORT_LEVEL=medium CLAUDE_CODE_DISABLE_CLAUDE_MDS=1
  every_world_has argv haiku --agent blockers-reviewer
}

@test "the caller's token is not in a turn's environment, nor in the wall's own" {
  a_case first-call c 'cat env /proc/1/environ >all-env; clean'

  graded_as ended 3

  run -1 grep -aq real-gh-token "$TMPDIR"/*/all-env
}

@test "a turn does not hold the caller's config lock" {
  a_case first-call c 'for fd in /proc/$$/fd/*; do echo "${fd##*/}"; done >fds; clean'
  exec 9>"$config/.lock"

  graded_as ended 3

  grep -qx 0 "$TMPDIR"/*/fds
  run -1 grep -qx 9 "$TMPDIR"/*/fds
}

@test "a reviewer reaches no chief skill, chief, relay or tmux, and still its other skills" {
  a_case reviewer c 'for p in chief claude-relay tmux; do $p; done >reached 2>/dev/null
cat "$skills_dir"/*/SKILL.md >>reached; clean'

  run eval_run reviewer

  [ "$status" -eq 0 ]
  [ "$(cat "$TMPDIR"/*/reached)" = "other text
other text" ]
}

@test "a harness without what the suite hides is refused before a seed" {
  a_case reviewer c clean
  mv "$harness/skills/chief" "$harness/skills/renamed"
  run --separate-stderr eval_run reviewer
  [ "$status" -eq 1 ]
  [ "$stderr" = "harness-dry-run: no such directory to hide from an eval turn: $harness/skills/chief" ]

  rm "$BATS_TEST_TMPDIR/chief/bin/chief"
  run --separate-stderr eval_run reviewer
  [ "$status" -eq 1 ]
  [ "$stderr" = "harness-dry-run: the harness has no chief to hide from an eval turn" ]
  [ ! -e "$BATS_TEST_TMPDIR/evals/reviewer/c/bug.tries" ]
}

# --- the run

@test "a harness that names no runtime, an unknown suite and a filled out dir are refused before a seed" {
  a_case first-call c clean
  a_case nope c clean
  run --separate-stderr eval_run nope
  [ "$status" -eq 1 ]
  [ "$stderr" = "harness-dry-run: no eval suite nope" ]

  mkdir -p "$out"
  touch "$out/meta.json"
  run --separate-stderr eval_run first-call
  [ "$status" -eq 1 ]
  [ "$stderr" = "harness-dry-run: $out holds files already" ]

  rm "$out/meta.json"
  echo "exit 1" >"$harness/bin/claude-kategory"
  run --separate-stderr eval_run first-call
  [ "$status" -eq 1 ]
  [ "$stderr" = "harness-dry-run: $harness/bin/claude-kategory names no runtime_path or no skills_dir" ]
  [ ! -e "$BATS_TEST_TMPDIR/evals/first-call/c/act.tries" ]
}

@test "six trials run at once and never a seventh" {
  # Each waits until six run, stays a while beside them and notes how many.
  a_case first-call c 'running=$HOME/.claude-kategory/running me=${PWD##*/}
mkdir -p "$running"; touch "$running/$me"
until set -- "$running"/*; [[ $# -ge 6 || -e $running.full ]]; do sleep 0.05; done
touch "$running.full"; sleep 0.5
set -- "$running"/*; echo $# >count
mv "$running/$me" .; clean'

  run eval_run first-call 8

  [ "${#lines[@]}" -eq 8 ]
  [ "$(cat "$TMPDIR"/*/count | sort -n | tail -n 1)" = 6 ]
  [ "$(jq -s length "$out"/c/8/act.jsonl)" -eq 3 ]
}

@test "a failed seed ends the run with its stderr and leaves no trial running" {
  a_case first-call a 'init; touch started; sleep 1000'
  a_case first-call b clean
  echo 'for ((i = 0; i < 400; i++)); do [[ -z $(ls "$3"/../*/started 2>/dev/null) ]] || break; sleep 0.05; done
echo "the seed says why" >&2; exit 3' >"$BATS_TEST_TMPDIR/evals/first-call/b/seed"

  run --separate-stderr eval_run first-call

  [ "$status" -eq 1 ]
  [[ $stderr == *"the seed of $BATS_TEST_TMPDIR/evals/first-call/b act failed:"*"the seed says why"* ]]
  wait_until no_client_runs
}

@test "an interrupted run leaves no trial running" {
  a_case first-call c 'init; touch started; sleep 1000'
  in_background eval_run first-call
  a_client_started() { [ -e "$(echo "$TMPDIR"/*/started)" ]; }
  wait_until a_client_started

  stop_background

  wait_until no_client_runs
}
