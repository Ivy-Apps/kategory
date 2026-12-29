# shellcheck shell=bash disable=SC2154 # set by another fragment: the assembled script is checked whole
# chief start new|round|item|revive <flags>: starts an agent's session for the chief
# session that calls it, in a tmux server of its own under Remote Control.
#
#   lock     one chief command at a time, held until the session is seen running
#   clone    for an item, its clone is trusted, or fail before anything merges
#   decide   `state chief start`: the kernel checks the caller, places and
#            locks the worktree, and prints the start as one JSON object
#   guard    no session that may still hold the run or the branch is running
#   trust    the worktree, or fail with what the user has to trust
#   record   `state chief launched`, for a launch, before its start; `state chief
#            revived`, for a revive, and `state chief round-started`, for a round
#            on an item of the watch, once it is confirmed
#   start    the session, with the id the kernel picked
#   confirm  until claude-sessions sees it: tmux starts even when Claude Code
#            exits at once
#
# On macOS nothing starts: the last two steps are a command to paste.
#
# chief archive <run>: ends the session of an agent that finished or stopped, and
# unlocks its worktree (archive.sh).
# chief archive --dead: closes every run whose session is gone and that is quiet
# for 24 h, and prints a line for each. Exit 1: some failed, the rest are closed.
# chief close-issue <flags>: closes one GitHub issue, whole in the kernel.
# chief admin --order <seq> <prompt> | --close: opens the one admin session, or
# ends it (admin.sh).
#
# stdout of the others above holds one line, what was done or that command. Exit
# 0 done, 2 refused with nothing done, 1 failed.
#
# chief open [<owner/name>...]: what is open now, a row each: the questions that
# wait, the agents that run and the PRs not merged. Exit 1: an error row says
# what could not be read.
# chief acts: what chief did for the user, newest first, from its own log.
# chief watch: waits until something is open for chief to act on, and prints it
# with what to do. It ends the older watch of this chief's run, so one runs at a
# time.
# chief merge <pr url> [--judged <head> "<why>"]: merges a PR the watch prints
# as approved.
# chief roadmap draft <item> --repo <owner/name>: opens the item's empty draft PR
# and sets it on the item. Run again, it makes only what is missing.
# chief roadmap <act> <item> ...: logs in chief's run what chief did about an
# item of its roadmap: park, retry, leave-open or deploy.
# chief seen <handle>...: these items the watch printed wake chief no more.
# chief take <handle>: this session works on the item, so it hides for 30 min.
# chief tell <run> [--item <handle>] "<text>": where the run's session takes
# messages, and the text to send. Exit 2: that session is gone, or a page of the
# handover is due: run its fix: line, then tell again.
# chief answer "<code> <answer>" ...: `state answer` of chief, then the same two.
# chief autonomous on|off "<words>" [--replaces <seq>]: switches the autonomous
# mode on the user's words, logged in chief's run.
#
# These nine are the kernel's: its output, words and exit codes are chief's.
#
# chief sessions alive|last-text|live ...: claude-sessions, for chief alone. Its
# output and exit codes are chief's, so exit 1 is a proven no and 2 "cannot tell".

main() {
  case "${1-}" in
    start)
      shift
      start "$@"
      ;;
    archive)
      shift
      archive "$@"
      ;;
    close-issue)
      shift
      close_issue "$@"
      ;;
    admin)
      shift
      admin "$@"
      ;;
    open | acts | merge | roadmap | seen | take | tell | answer | autonomous) in_kernel "$@" ;;
    watch) watch "$@" ;;
    sessions)
      shift
      sessions "$@"
      ;;
    -h | --help) usage ;;
    *)
      usage >&2
      exit 2
      ;;
  esac
}

usage() {
  echo "usage: chief start new|round|item|revive ... (chief start --help lists each one's flags)"
  echo "       chief archive <run> | --dead"
  echo "       chief close-issue ... (chief close-issue --help lists its flags)"
  echo "       chief admin --order <seq> <prompt> | --close"
  echo "       chief open [<owner/name>...]"
  echo "       chief acts"
  echo "       chief watch"
  echo "       chief merge <pr url> [--judged <head> \"<why>\"]"
  echo "       chief roadmap draft <item> --repo <owner/name>"
  echo "       chief roadmap park|retry|leave-open|deploy <item> ... (chief roadmap --help lists each one)"
  echo "       chief seen <handle>..."
  echo "       chief take <handle>"
  echo "       chief tell <run> [--item <handle>] \"<text>\""
  echo "       chief answer \"<code> <answer>\" --said \"<words>\" | --quote \"<line>\" [--file <path>]"
  echo "       chief autonomous on|off \"<the user's words>\" [--replaces <seq>]"
  echo "       chief sessions alive <session id> | last-text <session id> | live"
  echo "         (exit 1 is a proven no: not running, or no text; exit 2 is \"cannot tell\")"
}

# in_kernel <verb> <args>: `state` knows no harness, so it is told which program
# answers for a session. Always this one, whatever the caller's environment says.
in_kernel() {
  CHIEF_SESSIONS=$sessions_program exec state chief "$@"
}

# watch <args>, the verb among them: the kernel's watch, once it is the only one
# of this chief.
watch() {
  local run
  # Its help, or a refusal: the kernel says it and watches nothing, so the older
  # watch must stay.
  if [ "$#" -gt 1 ]; then
    in_kernel "$@"
  fi
  run=$(state chief check) || no_watch "$?"
  take_watch "$run"
  in_kernel "$@"
}

# no_watch <exit of the check>: ends as the kernel's own watch does, whose last
# line tells chief what to do. The check said why on stderr.
no_watch() {
  case "$1" in
    2) echo "watch: not chief" ;;
    *) echo "watch: error" ;;
  esac
  exit "$1"
}

# take_watch <run>: holds fd 8 on the watch lock of that run, for as long as
# this process lives, `state` after its exec included, but not the children of
# `state`. The file names its holder, which is ended first. A holder is
# signalled only while the lock is taken and its pid still has the start time
# written there: a pid used again is another process. The file is never deleted,
# as a second one would be a second lock.
take_watch() {
  local dir file line holder
  dir=$(state_dir)
  file="$dir/watch-$1"
  # Appending: opening it must not empty the holder's line.
  exec 8>>"$file"
  if ! flock -n 8; then
    IFS= read -r line <"$file" || line=
    # shellcheck disable=SC2310 # no start time means the process is gone
    if holder=$(process_line "${line%% *}") && [ "$holder" = "$line" ]; then
      kill -TERM "${line%% *}" 2>/dev/null || true
    fi
    flock -w "$watch_seconds" 8 ||
      refuse "another watch of this chief still runs after $watch_seconds s" \
        "stop its background task, then run this one again"
  fi
  process_line "$$" >"$file"
}

# process_line <pid>: "<pid> <start time>", which no other process ever has; 1
# when it is gone. An exec keeps both.
process_line() {
  local os stat started
  local -a fields
  os=$(uname -s)
  if [ "$os" = Darwin ]; then
    started=$(LC_ALL=C TZ=UTC /bin/ps -o lstart= -p "$1") || return 1
  else
    stat=$(cat "/proc/$1/stat" 2>/dev/null) || return 1
    # Field 22, starttime, counted from field 3, the first after the name, which
    # may hold spaces and parentheses: proc_pid_stat(5).
    read -r -a fields <<<"${stat##*) }"
    started=${fields[19]}
  fi
  printf '%s %s\n' "$1" "$started"
}

# sessions <args>: read only, so it takes no lock. A caller that is not chief gets
# exit 2 whatever the check's own exit: 1 would read as a proven no.
sessions() {
  state chief check >/dev/null || exit 2
  exec claude-sessions "$@"
}

start() {
  # The kernel parses the flags, so its help is the only list of them.
  case " ${1-} ${2-} " in
    *" --help "* | *" -h "*)
      state chief start "$@"
      return
      ;;
    *) ;;
  esac
  take_lock
  if [ "${1-}" = item ]; then trust_clone "$@"; fi

  local planned
  # A refusal's exit and words are the kernel's. A process git leaves behind
  # must not keep the lock, so the kernel does not get it. Without the sessions
  # program no session is provably gone (in_kernel).
  planned=$(CHIEF_SESSIONS=$sessions_program state chief start "$@" 9>&-) || exit
  check_planned "$planned"

  local session title worktree prompt item kind run repo branch building tmux_name platform
  session=$(jq -r .session <<<"$planned")
  title=$(jq -r .title <<<"$planned")
  worktree=$(jq -r .worktree <<<"$planned")
  prompt=$(jq -r .prompt <<<"$planned")
  item=$(jq -r '.item // empty' <<<"$planned")
  kind=$(jq -r .case.kind <<<"$planned")
  platform=$(platform_of)

  refuse_running "$planned"
  trust_or_refuse "$worktree" "run the same command again"
  case "$kind" in
    revive)
      # Named after the run, so tmux itself refuses a second revive of it.
      run=$(jq -r .case.run <<<"$planned")
      tmux_name="chief-$run"
      ;;
    launch)
      repo=$(jq -r .case.repo <<<"$planned")
      branch=$(jq -r .case.branch <<<"$planned")
      tmux_name=$(launch_name "$session")
      building=$(jq -c .case.roadmap <<<"$planned")
      record_launch "$repo" "$worktree" "$branch" "$title" "$session" "$building"
      ;;
    *)
      echo "chief: a start of kind $kind, which check_planned lets through and start does not know" >&2
      exit 1
      ;;
  esac

  if [ "$platform" = darwin ]; then
    if [ "$kind" = revive ]; then
      # Nothing here can tell that an earlier one was printed: a revive is not
      # recorded, and no tmux session holds its name.
      echo "chief: a revive printed earlier for this run would start a second session on it: paste only the newest command" >&2
    fi
    print_command "$worktree" "$title" "$prompt" "$session"
  else
    start_or_fail "$worktree" "$tmux_name" "$platform" "$title" "$prompt" "$session"
    confirm "$session" "$tmux_name"
    if [ "$kind" = revive ]; then
      record_revive "$run" "$session" "$item"
    elif [ -n "$item" ]; then
      record_round "$item"
    fi
    printf 'chief: started "%s", session %s, in %s\n' "$title" "$session" "$worktree"
  fi
}

# trust_clone <flags of start item>: the kernel merges into the item's branch
# before it answers, so an untrusted clone is refused ahead of it. A --repo that
# is missing or no repository is the kernel's to refuse.
trust_clone() {
  local dir="" main
  while [ $# -gt 0 ]; do
    case "$1" in
      --repo) dir=${2-} ;;
      --repo=*) dir=${1#*=} ;;
      *) ;;
    esac
    shift
  done
  main=$([ -z "$dir" ] || main_checkout "$dir" 2>/dev/null)
  [ -z "$main" ] || trust_or_refuse "$main" "run the same command again"
}

close_issue() {
  # The kernel parses the flags, so its help is the only list of them.
  case "${1-}" in
    -h | --help)
      state chief close-issue --help
      return
      ;;
    *) ;;
  esac
  take_lock
  state chief close-issue "$@" 9>&-
}

# Holds fd 9 on the lock file until this script ends. A child that outlives it
# would keep the lock, so each one that may is started with 9>&-. Not {fd}: a
# redirection of a named one outlives its command and would drop the lock here.
take_lock() {
  local dir
  dir=$(state_dir)
  exec 9>"$dir/start.lock"
  flock -w "$lock_seconds" 9 ||
    refuse "another chief command still runs after $lock_seconds s" "run this one again once it is done"
}

# state_dir: the folder of chief's locks, made when there is none.
state_dir() {
  local dir="${XDG_STATE_HOME:-$HOME/.local/state}/chief"
  mkdir -p "$dir"
  printf '%s\n' "$dir"
}

# check_planned <json>: the kernel's start, every field this script reads. The
# ids are single words, as they become tmux names and are listed one a line.
check_planned() {
  jq -e '
    def text: type == "string" and length > 0;
    def id: type == "string" and test("\\A[A-Za-z0-9_-]+\\z");
    def ids: type == "array" and all(id);
    def item: type == "string" and test("\\A[^\\s,]+\\z");
    (.session | id) and (.title | text)
      and (.worktree | text) and (.prompt | text)
      and (.dead | ids) and (.tmux_gone | ids)
      and (.item | . == null or id)
      and (.case
        | (.kind == "launch" and (.repo | text) and (.branch | text)
            and has("roadmap")
            and (.roadmap | . == null
              or (type == "object" and (.item | item)
                and (.bases | type == "array" and all(item)))))
          or (.kind == "revive" and (.run | id)))
  ' <<<"$1" >/dev/null || {
    echo "chief: state chief start printed no start this chief can read, so nothing was started" >&2
    echo "fix: update chief and state to the same version" >&2
    exit 1
  }
}

# refuse_running <json>: refuses while a session that may hold the run or the
# branch still runs. Its tmux session counts too: one that waits on a dialog
# never shows as running, but goes on once answered.
refuse_running() {
  local id name dead tmux_gone status
  dead=$(jq -r '.dead[]' <<<"$1")
  tmux_gone=$(jq -r '.tmux_gone[]' <<<"$1")
  for id in $dead; do
    status=0
    claude-sessions alive "$id" >/dev/null || status=$?
    case "$status" in
      1) ;;
      0) refuse "session $id still works on this" "message that session, or end it first" ;;
      *) refuse "cannot tell whether session $id still works on this" "run the same command again" ;;
    esac
    name=$(launch_name "$id")
    refuse_tmux "$name"
  done
  for name in $tmux_gone; do
    refuse_tmux "$name"
  done
}

refuse_tmux() {
  # shellcheck disable=SC2310 # a predicate
  if tmux_runs "$1"; then
    refuse "a session started for this is still open in tmux: $1" \
      "look at it with: tmux -L $1 attach, and end it before a new start"
  fi
}

# launch_name <session id>: the tmux name a launch gets, found again from its id.
launch_name() {
  printf 'chief-%s\n' "${1:0:8}"
}

# record_launch <repo> <worktree> <branch> <title> <session id> <roadmap item and
# its bases, as check_planned lets them through, or null>
record_launch() {
  local flags
  local -a building=()
  flags=$(jq -r 'values | "--roadmap-item=\(.item)", "--base=\(.bases[])"' <<<"$6")
  if [ -n "$flags" ]; then
    mapfile -t building <<<"$flags"
  fi
  state chief launched --repo "$1" --worktree "$2" --branch "$3" \
    --title "$4" --session "$5" "${building[@]}" >&2
}

# record_revive <run> <session id> <item, empty for none>: the session runs, so a record that fails is
# told and fails nothing: the watch then shows the item again.
record_revive() {
  state chief revived "$1" --session "$2" ${3:+--item "$3"} >&2 9>&- ||
    echo "chief: the revive is not in chief's log, so chief watch may show the run again" >&2
}

# record_round <item>: as record_revive, for the item a round was started for.
record_round() {
  state chief round-started "$1" >&2 9>&- ||
    echo "chief: the round is not in chief's log, so chief watch may show the PR again" >&2
}

# print_command <dir> <title> <prompt> <session id>: one line that starts the
# session from any terminal. That terminal has neither this session's config
# dir, where the login and the trust are, nor its PATH, where `state` is.
print_command() {
  local dir=$1 title=$2 prompt=$3 session=$4
  local -a line=("PATH=$PATH") command=()
  if [ -n "${CLAUDE_CONFIG_DIR-}" ]; then
    line+=("CLAUDE_CONFIG_DIR=$CLAUDE_CONFIG_DIR")
  fi
  session_command "$title" "$prompt" --session-id "$session" --name "$title"
  line+=("${command[@]}")
  printf 'cd %s && env %s\n' "${dir@Q}" "${line[*]@Q}"
}

# start_or_fail <dir> <tmux name> <platform> <title> <prompt> <session id>
start_or_fail() {
  # shellcheck disable=SC2310 # its last command is the start, whose status it returns
  if ! start_session "$1" "$2" "$3" "$4" "$5" --session-id "$6" --name "$4" 9>&-; then
    refuse_tmux "$2"
    echo "chief: tmux did not start the session $2" >&2
    exit 1
  fi
}

# confirm <session id> <tmux name>: waits until the session shows as running.
# "Cannot tell" is a not yet: Claude Code may be writing its record.
confirm() {
  local deadline=$((SECONDS + confirm_seconds))
  until claude-sessions alive "$1" >/dev/null 2>&1; do
    # shellcheck disable=SC2310 # a predicate
    if ! tmux_runs "$2"; then
      echo "chief: session $1 exited at once, and its tmux session $2 is gone" >&2
      echo "fix: run the same command again" >&2
      exit 1
    fi
    if [ "$SECONDS" -ge "$deadline" ]; then
      echo "chief: session $1 did not show as running within $confirm_seconds s, but its tmux session $2 still runs" >&2
      echo "fix: look at it with: tmux -L $2 attach, and start no second one while it is there" >&2
      exit 1
    fi
    sleep 0.2
  done
}

# refuse <what> <fix>
refuse() {
  echo "chief: $1" >&2
  echo "fix: $2" >&2
  exit 2
}
