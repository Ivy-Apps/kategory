# shellcheck shell=bash disable=SC2154,SC2312 # set by another fragment, and the assembled script, checked whole, has the pipefail that keeps a pipe's failure
# What claude-kategory-rc adds between link.sh and load.sh: it refuses where a
# phone could not work or an agent could not hand over, trusts the repository,
# then turns the command load.sh execs into a Remote Control server that starts
# again after a stop (serve-loop.sh). "$@" already holds link.sh's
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
repository=$(git rev-parse --show-toplevel) ||
  refuse "run this in a git repository: each agent you start from your phone gets its own worktree."

"$claude_bin" auth status | jq -e '.authMethod == "claude.ai"' >/dev/null ||
  refuse "Remote Control needs a claude.ai login. Run: claude-kategory auth login" \
    "An API key or a provider such as Bedrock does not work here: unset it first."

# Starting a server here is the user's yes to this repository. Claude Code would
# ask for it in this tab, where nobody may sit. No write when nothing is
# missing: Claude Code writes the same file.
# shellcheck disable=SC2310 # a predicate, and a write that checks each step
asks_nothing "$repository" || trust "$repository" ||
  refuse "could not record in $CLAUDE_CONFIG_DIR/.claude.json that you trust $repository."

# Each agent gets its own worktree, unless the user chose with --spawn. A
# user's --continue or --session-id clashes with it, on purpose:
# docs/KATEGORY.md says so.
spawn=(--spawn worktree)
for argument in "$@"; do
  case $argument in
    --spawn | --spawn=*) spawn=() ;;
    *) ;;
  esac
done

cat >&2 <<'NOTICE'
Remote Control: agents you start from your phone act as you, with your files and keys.
They show in HERDR only after their first relay.
NOTICE
[ "${#spawn[@]}" = 0 ] ||
  echo "The first agent works in this folder. The others each get their own worktree." >&2

# It also holds the machine awake between two runs of the server. A trial first:
# without a system bus or the right to it, systemd-inhibit ends before it runs
# the server.
if ! "${keep_awake[@]}" true >/dev/null 2>&1; then
  echo "claude-kategory-rc: this computer may go to sleep while the server runs. Your phone cannot reach it then." >&2
  keep_awake=()
fi

# Tells the relay to put the next agent under Remote Control too, and the hooks
# to say that the user is away (default.nix, `withRemoteText`). Claude
# Code's own sign, the bridge session id, is unset while the session is offline.
export CLAUDE_RELAY_REMOTE_CONTROL=1

# permission-mode.sh set it if the user passed a mode. The relay's next agent
# starts in it as well.
export CLAUDE_RELAY_PERMISSION_MODE="${CLAUDE_RELAY_PERMISSION_MODE:-auto}"

# An agent waits out a rate or usage limit: nobody is there to start it again.
export CLAUDE_CODE_RETRY_WATCHDOG=1

set -- "${keep_awake[@]}" "${serve_loop[@]}" "$claude_bin" remote-control \
  --permission-mode "$CLAUDE_RELAY_PERMISSION_MODE" "${spawn[@]}" "$@"
claude_bin=$1
shift
