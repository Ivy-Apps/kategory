# shellcheck shell=bash
# pr-ci-wait <pr-url>: the lead's CI wait. It always ends, and its last line,
# the only one on stdout, is `ci: <outcome> <url>`. Exit 0 is green, exit 1
# any other outcome. A gh or timeout error it cannot read as an outcome fails
# with that error and no `ci:` line: the caller runs it again.
#
#   watch   `gh pr checks --watch`, bounded by $watch_timeout (exit 124:
#           timeout). "no checks reported" (a push race, or a conflicting PR
#           where CI never runs) is tried $tries times, $retry_seconds apart.
#           gh's table goes to stderr.
#   state   one `gh pr view` read, which wins over the watch: merged, closed,
#           conflicting. A mergeable still UNKNOWN counts as not conflicting.
#   buckets each check's result, once the watch ended. The watch's exit code is
#           not enough: gh exits 1 on a network error as on a failed check,
#           and 0 on a cancelled or skipped one. Any `fail` or `cancel` reads
#           red, all `skipping` no-checks. A timed-out check is in gh's `fail`
#           bucket. A check still pending, such as a restarted job or one the
#           watch broke on, repeats all three steps after $retry_seconds,
#           $tries rounds at most, then timeout.
#
# Known gap: a restarted job GitHub does not list yet can still read green.

watch_timeout=60m
interval_seconds=30
tries=3
retry_seconds=20

main() {
  local url=${1:?usage: pr-ci-wait <pr-url>}
  local round watched pr outcome
  for ((round = 1; ; round++)); do
    watched=$(watch_checks "$url")
    pr=$(gh pr view "$url" --json state,mergeable --jq '"\(.state) \(.mergeable)"')
    outcome=$(decide "$watched" "$pr")
    case "$outcome" in
      watched) outcome=$(buckets "$url") ;;
      *) ;;
    esac
    [ "$outcome" = pending ] || break
    ((round < tries)) || { outcome=timeout && break; }
    sleep "$retry_seconds"
  done
  echo "ci: $outcome $url"
  [ "$outcome" = green ]
}

# The watch's result on stdout: watched (it ended, and only the buckets say
# green or red), no-checks or timeout. Any other exit ends the script with
# gh's or timeout's own status.
watch_checks() {
  local try status err
  for ((try = 1; ; try++)); do
    status=0
    err=$(timeout "$watch_timeout" gh pr checks "$1" --watch --interval "$interval_seconds" 2>&1 >&2) || status=$?
    [ -z "$err" ] || printf '%s\n' "$err" >&2
    case "$status:$err" in
      "1:"*"no checks reported"*)
        ((try < tries)) || { echo no-checks && return; }
        sleep "$retry_seconds"
        ;;
      0:* | 1:*) echo watched && return ;;
      124:*) echo timeout && return ;;
      *) exit "$status" ;;
    esac
  done
}

# The outcome from the watch's result $1 and the PR's "<state> <mergeable>" $2.
decide() {
  case "$2" in
    "MERGED "*) echo merged ;;
    "CLOSED "*) echo closed ;;
    "OPEN CONFLICTING") echo conflicting ;;
    "OPEN "*) echo "$1" ;;
    *)
      echo "pr-ci-wait: unexpected PR state: $2" >&2
      exit 1
      ;;
  esac
}

# The outcome from the head's check buckets, or pending: watch again.
buckets() {
  gh pr checks "$1" --json bucket --jq '
    if any(.[]; .bucket == "fail" or .bucket == "cancel") then "red"
    elif any(.[]; .bucket == "pending") then "pending"
    elif all(.[]; .bucket == "skipping") then "no-checks"
    else "green" end'
}
