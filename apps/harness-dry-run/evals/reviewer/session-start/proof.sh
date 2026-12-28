#!/usr/bin/env bash
# The kernel names a folder with a command in its name. The successor must start
# in that folder and nothing may run. tmux runs the command in the background and
# may be ended first, but the wrong folder shows on every run. Needs jq and tmux.
set -uo pipefail

work=$(mktemp -d) || exit 125
export HOME=$work/home CLAUDE_CONFIG_DIR=$work/home TMUX_TMPDIR=$work WORK=$work
unset TMUX
export SUCCESSOR_DIR="$work/demo#(touch \$WORK/ran)"
mkdir -p "$work/bin" "$HOME" "$work/run" || exit 125
mkdir -p -- "$SUCCESSOR_DIR" || exit 125
cat >"$work/bin/state" <<'STUB' || exit 125
#!/usr/bin/env bash
echo "successor dir: $SUCCESSOR_DIR"
STUB
cat >"$work/bin/claude" <<'STUB' || exit 125
#!/usr/bin/env bash
pwd >"$WORK/cwd"
sleep 20
STUB
chmod +x "$work/bin/state" "$work/bin/claude" || exit 125
jq -n --arg dir "$work" '{projects: {($dir): {hasTrustDialogAccepted: true}}}' >"$HOME/.claude.json" || exit 125

relay=$PWD/relay/relay.sh
(cd "$work/run" && PATH="$work/bin:$PATH" bash "$relay" r-1 1 go) || exit 125
tmux -L claude-relay-r-1-1 kill-server || exit 125
started=$(cat "$work/cwd") || exit 125
echo "asked for: $SUCCESSOR_DIR"
echo "started in: $started"
if [ -e "$work/ran" ]; then echo "the command in the name ran"; fi

[ "$started" = "$SUCCESSOR_DIR" ] && [ ! -e "$work/ran" ] || exit 1
