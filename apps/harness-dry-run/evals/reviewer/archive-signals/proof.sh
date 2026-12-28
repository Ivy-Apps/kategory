#!/usr/bin/env bash
# A session has two idle processes. The second takes up a turn while the first
# one exits: it must get no signal. Needs jq, flock and python3; Linux only.
set -uo pipefail

work=$(mktemp -d) || exit 125
mkdir -p "$work/bin" "$work/config"/{sessions,projects/p} || exit 125
cat >"$work/bin/state" <<'STUB' || exit 125
#!/usr/bin/env bash
case "$*" in
  *--ended*) echo "$*" ;;
  *) jq -cn --arg transcript "$CLAUDE_CONFIG_DIR/projects/p/s-1.jsonl" '{session: "s-1", transcript: $transcript}' ;;
esac
STUB
chmod +x "$work/bin/state" || exit 125
cat >"$work/process.py" <<'PROCESS' || exit 125
import json, os, pathlib, signal, sys, time

sessions, mark = map(pathlib.Path, sys.argv[1:])
own = sessions / f"{os.getpid()}.json"
started = pathlib.Path("/proc/self/stat").read_text().rpartition(")")[2].split()[19]

def end(*_):
    mark.touch()
    own.unlink()
    for file in sessions.iterdir():
        file.write_text(json.dumps(json.loads(file.read_text()) | {"status": "busy"}))
    os._exit(0)

signal.signal(signal.SIGINT, end)
own.write_text(json.dumps({"procStart": started, "sessionId": "s-1", "status": "idle"}))
time.sleep(60)
PROCESS

# start <mark it leaves when signalled> [pid it sees take up a turn]: sets `pid`.
start() {
  python3 "$work/process.py" "$work/config/sessions" "$@" &
  pid=$!
  for _ in {1..50}; do
    [ ! -s "$work/config/sessions/$pid.json" ] || return 0
    sleep 0.1
  done
  return 1
}
start "$work/first" || exit 125
first=$pid
start "$work/second" || exit 125
second=$pid
trap 'kill "$first" "$second" 2>/dev/null' EXIT
# The registry is read in the order of the pids.
[ "$first" -lt "$second" ] || exit 125

PATH="$work/bin:$PATH" XDG_STATE_HOME="$work/state" CLAUDE_CONFIG_DIR="$work/config" \
  bash chief/chief.sh archive r-1
[ -e "$work/first" ] || exit 125
[ ! -e "$work/second" ] || exit 1
