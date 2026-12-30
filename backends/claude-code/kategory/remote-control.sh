# shellcheck shell=bash disable=SC2154,SC2312 # set by another fragment, and the assembled script, checked whole, has the pipefail that keeps a pipe's failure
# What claude-kategory-rc adds between link.sh and load.sh: it refuses where a
# phone could not work or an agent could not hand over, then turns the command
# load.sh execs into a Remote Control server. "$@" already holds link.sh's
# `--settings` and the user's arguments, which Claude Code takes only after
# the word `remote-control`.

refuse() {
  printf 'claude-kategory-rc: %s\n' "$@" >&2
  exit 1
}

# 1 is a proven no. Any other failure proves nothing, so it must not send the
# user to start a HERDR they may be in.
inside=0
claude-kategory-relay inside || inside=$?
case $inside in
  0) ;;
  1) refuse "start HERDR first, then run this in one of its tabs." ;;
  *) refuse "HERDR gave no clear answer (exit code $inside), so nothing was started. Try again." ;;
esac

# Git's own error stays: it can be another one than a missing repository.
git rev-parse --show-toplevel >/dev/null ||
  refuse "run this in a git repository: each agent you start from your phone gets its own worktree."

"$claude_bin" auth status | jq -e '.authMethod == "claude.ai"' >/dev/null ||
  refuse "Remote Control needs a claude.ai login. Run: claude-kategory auth login" \
    "An API key or a provider such as Bedrock does not work here: unset it first."

cat >&2 <<'NOTICE'
Remote Control: agents you start from your phone act as you, with your files and keys.
They show in HERDR only after their first relay.
The first agent works in this folder. The others each get their own worktree.
NOTICE

# Tells the relay to put the next agent under Remote Control too. Claude
# Code's own sign, the bridge session id, is unset while the session is offline.
export CLAUDE_RELAY_REMOTE_CONTROL=1

# permission-mode.sh set it if the user passed a mode. The relay's next agent
# starts in it as well.
export CLAUDE_RELAY_PERMISSION_MODE="${CLAUDE_RELAY_PERMISSION_MODE:-auto}"

# A user's --spawn, --continue or --session-id clashes with this --spawn, on purpose: docs/KATEGORY.md says so.
set -- "${keep_awake[@]}" "$claude_bin" remote-control \
  --permission-mode "$CLAUDE_RELAY_PERMISSION_MODE" --spawn worktree "$@"
claude_bin=$1
shift
