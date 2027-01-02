# shellcheck shell=bash disable=SC2154,SC2312 # set by another fragment, and the assembled script, checked whole, has the pipefail that keeps a pipe's failure
# What a Remote Control server needs before it starts, for claude-kategory-rc
# and for what kategory-factory runs before it opens tabs. Each brings its own
# `refuse`, which prints its arguments and ends it.

need_login() {
  "$claude_bin" auth status | jq -e '.authMethod == "claude.ai"' >/dev/null ||
    refuse "Remote Control needs a claude.ai login. Run: claude-kategory auth login" \
      "An API key or a provider such as Bedrock does not work here: unset it first."
}

# trust_folder <dir>: starting a server there is the user's yes to it. Claude
# Code would ask for it in the server's tab, where nobody may sit. No write
# when nothing is missing: Claude Code writes the same file, so a write is read
# back (record_answers, ../relay/session.sh).
trust_folder() {
  # shellcheck disable=SC2310 # a predicate, and a write that checks each step
  asks_nothing "$1" || record_answers "$1" trust "$1" ||
    refuse "could not record in $CLAUDE_CONFIG_DIR/.claude.json that you trust $1."
}
