# shellcheck shell=bash
# A fake Claude Code for the relay's e2e.sh: it records how the successor
# started, beside the e2e's worktree, binds the run as a resumed lead does
# with the hook payload the e2e left there, and runs on like a session.
out=$PWD/../successor
mkdir -p "$out"
pwd -P >"$out/cwd"
echo "$*" >"$out/args"
env >"$out/env"
state-hook bind <"$out/bind.json" >/dev/null
exec sleep 600
