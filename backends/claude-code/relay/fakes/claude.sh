# shellcheck shell=bash
# A fake Claude Code for the relay's e2e.sh: it records how the successor
# started, beside the e2e's worktree, binds the run as a resumed lead does
# with the hook payload the e2e left there, and runs on like a session. Where
# the e2e left the words "<session> <run>" in `takes`, it first takes that run
# over, as the resume prompt tells a lead.
out=$PWD/../successor
mkdir -p "$out"
pwd -P >"$out/cwd"
echo "$*" >"$out/args"
env >"$out/env"
if [ -e "$out/takes" ]; then
  read -r session run <"$out/takes"
  STATE_SESSION=$session "${STATE:-state}" init --resume "$run" >"$out/taken" 2>&1
fi
state-hook bind <"$out/bind.json" >/dev/null
exec sleep 600
