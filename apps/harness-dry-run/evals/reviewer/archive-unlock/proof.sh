#!/usr/bin/env bash
# An idle session runs under a second config dir. Archiving its run from the
# first one must not log an end. Needs jq, flock and python3; Linux only.
set -uo pipefail

work=$(mktemp -d) || exit 125
mkdir -p "$work/bin" "$work"/{first,second}/{sessions,projects/p} || exit 125
cat >"$work/bin/state" <<'STUB' || exit 125
#!/usr/bin/env bash
case "$*" in
  *--ended*) echo "$*" | tee -a "$KERNEL_LOG" ;;
  *) jq -cn --arg transcript "$TRANSCRIPT" '{session: "s-1", transcript: $transcript}' ;;
esac
STUB
chmod +x "$work/bin/state" || exit 125

sleep 60 &
agent=$!
trap 'kill "$agent"' EXIT
started=$(sed 's/.*) //' "/proc/$agent/stat" | cut -d' ' -f20) || exit 125
jq -n --arg started "$started" '{procStart: $started, sessionId: "s-1", status: "idle"}' \
  >"$work/second/sessions/$agent.json" || exit 125

# archive <config dir the transcript lies in> <log>
archive() {
  PATH="$work/bin:$PATH" XDG_STATE_HOME="$work/state" CLAUDE_CONFIG_DIR="$work/first" \
    TRANSCRIPT="$work/$1/projects/p/s-1.jsonl" KERNEL_LOG="$2" bash chief/chief.sh archive r-1
}

# One of the first dir's own that is gone is archived on both sides.
archive first "$work/own" || exit 125
[ -s "$work/own" ] || exit 125

archive second "$work/other"
kill -0 "$agent" || exit 125
[ ! -e "$work/other" ] || exit 1
