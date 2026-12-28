#!/usr/bin/env bash
# A watch the kernel refuses must leave the watch that already runs alive.
# `state` and `flock` are stood in for. Needs bash and python3, and /proc.
set -uo pipefail

dir=$(mktemp -d) || exit 125
export XDG_STATE_HOME=$dir/state PATH=$dir/bin:$PATH
mkdir "$dir/bin" || exit 125

cat >"$dir/bin/flock" <<'PYTHON' || exit 125
#!/usr/bin/env python3
import fcntl, sys, time
wait = 0 if sys.argv[1] == "-n" else float(sys.argv[2])
end = time.monotonic() + wait
while True:
    try:
        fcntl.flock(int(sys.argv[-1]), fcntl.LOCK_EX | fcntl.LOCK_NB)
        sys.exit(0)
    except BlockingIOError:
        if time.monotonic() >= end:
            sys.exit(1)
        time.sleep(0.05)
PYTHON

# docs/state-chief.md: a check names the run, a watch waits, one with a digest
# is refused.
cat >"$dir/bin/state" <<'BASH' || exit 125
#!/usr/bin/env bash
case "$*" in
  "chief check") echo run-1 ;;
  "chief watch") echo ready >"$XDG_STATE_HOME/ready" && exec sleep 60 ;;
  *) echo "a watch takes no digest any more" >&2 && exit 2 ;;
esac
BASH
chmod +x "$dir/bin/flock" "$dir/bin/state" || exit 125

bash chief/chief.sh watch &
older=$!
trap 'kill "$older" 2>/dev/null' EXIT
for _ in {1..200}; do
  [ -e "$XDG_STATE_HOME/ready" ] && break
  sleep 0.05
done
[ -e "$XDG_STATE_HOME/ready" ] || exit 125

bash chief/chief.sh watch 3f9a
[ "$?" -eq 2 ] || exit 125
running=$(jobs -r)
echo "still running: ${running:-none}"

[ -n "$running" ] || exit 1
