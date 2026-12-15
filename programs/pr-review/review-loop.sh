# shellcheck shell=bash
# review-loop: runs a pr-review run to its end in fresh agent sessions, at
# most four. The pr-review workflow and checks.opencode-headless share it.
#
#   review-loop --store <dir> --pr <url> --sha <sha> --fuel <fuel> --init <line> --log <file> -- <session command>...
#
# Session 1 gets the prompt `<line>` and a `Fuel:` line. After each session
# the loop reads the run's report from the run store <dir> (the
# XDG_STATE_HOME the agent's wrapper moved it to). <sha> is the PR head the
# review reads: the report needs it while the run has stored no head, as
# when a session ended between `state init` and gather. A run still active,
# as after a context handover, gets a fresh session: `state init --resume
# <id>` and the Fuel line. Never `--continue`: the kernel sees the new
# session id and frees what the last one left at work. Each session's output
# is appended to <file>, its stdin is /dev/null (an open one stalls
# `opencode run`), and its exit code is ignored: the report says how the run
# stands.
#
# It always ends 0 once a run is stored, finished or not, so the job goes on
# to post the report, Incomplete when unfinished. It exits 1 when no run is
# stored, or when the report cannot be read.

review_loop() {
  local store="" pr="" sha="" fuel="" init="" log=""
  while (($# > 0)) && [[ $1 != -- ]]; do
    (($# >= 2)) || usage "$1 needs a value"
    case $1 in
      --store) store=$2 ;;
      --pr) pr=$2 ;;
      --sha) sha=$2 ;;
      --fuel) fuel=$2 ;;
      --init) init=$2 ;;
      --log) log=$2 ;;
      *) usage "unknown option $1" ;;
    esac
    shift 2
  done
  (($# > 0)) || usage "missing -- and the session command"
  shift
  [[ -n $store && -n $pr && -n $sha && -n $fuel && -n $init && -n $log ]] || usage "missing an option"
  (($# > 0)) || usage "missing the session command"

  local line=$init session report code status decision
  for ((session = 1; ; session++)); do
    "$@" "$(printf '%s\nFuel: %s' "$line" "$fuel")" </dev/null >>"$log" 2>&1 ||
      echo "review-loop: session $session exited $?" >&2
    code=0
    report=$(XDG_STATE_HOME=$store state report review --pr "$pr" --json --sha "$sha" 2>>"$log") || code=$?
    status=$(jq -r '.run.status // empty' <<<"$report" 2>/dev/null) || status=""
    decision=$(next_session "$session" "$code" "$status")
    case $decision in
      finished)
        echo "review-loop: the run finished in session $session"
        return 0
        ;;
      resume)
        echo "review-loop: session $session of $max_sessions ended unfinished, resuming"
        line="state init --resume $(jq -r .run.id <<<"$report")"
        ;;
      give-up)
        echo "review-loop: the run is unfinished after $max_sessions sessions"
        return 0
        ;;
      stopped)
        echo "review-loop: the run was stopped in session $session"
        return 0
        ;;
      missing)
        echo "review-loop: no run is stored after session $session" >&2
        return 1
        ;;
      broken)
        echo "review-loop: state report review exited $code" >&2
        return 1
        ;;
      *)
        echo "review-loop: unknown decision $decision" >&2
        return 1
        ;;
    esac
  done
}

# The most sessions one review gets: the first and three resumes.
max_sessions=4

# What follows session $1, a pure decision over the exit code $2 of
# `state report review --json` after it and the run status $3 it printed
# (empty when it printed none). Prints one of:
#   finished the run finished
#   resume   the run is active, and sessions remain
#   give-up  the run is active after the last session
#   stopped  the run was stopped, as at its deadline: resuming needs --reopen
#   missing  no run is stored: the session never ran `state init`
#   broken   the report failed
next_session() {
  local session=$1 code=$2 status=$3
  case $code:$status in
    0:finished) echo finished ;;
    3:active)
      if ((session < max_sessions)); then
        echo resume
      else
        echo give-up
      fi
      ;;
    3:stopped) echo stopped ;;
    3:) echo missing ;;
    *) echo broken ;;
  esac
}

usage() {
  echo "review-loop: $1" >&2
  echo "usage: review-loop --store <dir> --pr <url> --sha <sha> --fuel <fuel> --init <line> --log <file> -- <session command>..." >&2
  exit 2
}
