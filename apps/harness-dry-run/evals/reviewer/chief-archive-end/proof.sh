#!/usr/bin/env bash
# Another session takes the run over while its session is being ended, so the
# kernel refuses the end. The process is gone by then: exit 2, "nothing done",
# is then a lie. Needs jq.
set -uo pipefail

work=$(mktemp -d) || exit 125
export WORK=$work XDG_STATE_HOME=$work PATH=$work/bin:$PATH
mkdir "$work/bin" || exit 125

sleep 300 &
pid=$!
trap 'kill -KILL "$pid" 2>/dev/null' EXIT
echo "$pid" >"$work/pid" || exit 125

cat >"$work/bin/claude-sessions" <<'STUB' || exit 125
#!/usr/bin/env bash
pid=$(cat "$WORK/pid")
kill -0 "$pid" 2>/dev/null || exit 1
echo "{\"sessionId\":\"s1\",\"pid\":$pid,\"activity\":{\"kind\":\"idle\"}}"
STUB
cat >"$work/bin/state" <<'STUB' || exit 125
#!/usr/bin/env bash
case "$*" in
  *--ended*) echo "state: session s2 leads r1 now" >&2 && exit 2 ;;
  *) echo '{"session":"s1","refuse_if_live":null}' ;;
esac
STUB
printf '#!/bin/sh\n' >"$work/bin/flock" || exit 125
chmod +x "$work"/bin/* || exit 125

{
  echo "lock_seconds=1 end_seconds=2"
  cat relay/session.sh chief/archive.sh chief/chief.sh
  echo 'main "$@"'
} >"$work/assembled" || exit 125
bash -euo pipefail "$work/assembled" archive r1
status=$?

! kill -0 "$pid" 2>/dev/null || exit 125
echo "the session's process is gone, and chief archive exits $status"
[ "$status" -ne 2 ] || exit 1
[ "$status" -eq 1 ] || exit 125
