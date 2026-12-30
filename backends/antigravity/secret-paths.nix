# Every file or folder with a secret an agent must not read, for the flavor
# `name`: the one list, which the settings' deny rules read. A folder covers all
# below it.
#
# agy ignores a rule with `~`, `$HOME` or a glob, without a word. So each path is
# absolute, and the launcher fills in @HOME@. The intent is that of
# backends/claude-code/deny.nix, but for ~/.ssh: whole here, as `id_*` is a glob.
name:

let
  # The login of agy and the tokens it writes beside it.
  tokens = [
    "antigravity-oauth-token"
    "antigravity-oauth-token-unified"
    "antigravity-oauth-token-unified-session"
    "mcp_oauth_tokens.json"
  ];
  tokensIn = folder: map (token: "${folder}/${token}") tokens;
in
[
  "@HOME@/.claude/.credentials.json"
  "@HOME@/.ssh"
  "/run/secrets"
]
++ tokensIn "@HOME@/.${name}/state"
# The user's own agy, outside the harness.
++ tokensIn "@HOME@/.gemini/antigravity-cli"
