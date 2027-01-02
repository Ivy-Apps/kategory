# shellcheck shell=bash
# A fake Claude Code for chief's e2e.sh: it records how it was started under
# $STARTED/<session id>, registers its process as Claude Code does, then does
# what an agent does first with its prompt: it runs the `state init` line, or
# resumes the run, and its hook binds it. The admin session starts no run. It
# runs on like a session.
# default.nix puts ../../test-support/bind.sh before it.
set -euo pipefail
prompt=${!#}
session=
previous=
for arg in "$@"; do
  [ "$previous" != --session-id ] || session=$arg
  previous=$arg
done
out=$STARTED/$session
mkdir -p "$out"
exec 2>"$out/stderr"
# First: what chief's run had logged by the time the session started.
state dump "$CHIEF_RUN" >"$out/chief-log"
pwd -P >"$out/cwd"
printf '%s\n' "$@" >"$out/args"
printf '%s\n' "${AGENT_RELAY-}" >"$out/relay"

# sessions/<pid>.json, which claude-sessions reads, its start time in the form
# Claude Code records on each system; `exec` keeps it and the pid.
os=$(uname -s)
if [ "$os" = Darwin ]; then
  lstart=$(LC_ALL=C TZ=UTC /bin/ps -o lstart= -p "$$")
  # Less the blanks ps pads it with.
  read -r start <<<"$lstart"
else
  # Field 22 of proc_pid_stat(5), the 20th after the process's name.
  stat=$(<"/proc/$$/stat")
  read -ra fields <<<"${stat##*) }"
  start=${fields[19]}
fi
jq -n --arg session "$session" --arg cwd "$PWD" --arg start "$start" --argjson pid "$$" \
  '{pid: $pid, sessionId: $session, cwd: $cwd, procStart: $start, status: "busy", messagingSocketPath: "/run/\($pid).sock"}' >"$out/registered"
mv "$out/registered" "$CLAUDE_CONFIG_DIR/sessions/$$.json"

export STATE_SESSION=$session
case "$prompt" in
  /deploy*) exec sleep 600 ;;
  "/engineer resume "*) init="state init --resume ${prompt##* }" ;;
  *) init=$(grep '^state init ' <<<"$prompt") ;;
esac
printed=$(bash -c "$init")
bind_payload "$session" "$PWD" "$PWD" "$printed" | state-hook bind >/dev/null
# Last, and whole at once: e2e.sh waits for it.
printf '%s\n' "$printed" >"$out/printed"
mv "$out/printed" "$out/bound"
exec sleep 600
