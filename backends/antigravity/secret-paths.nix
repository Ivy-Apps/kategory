# Every file or folder with a secret an agent must not read: the one list, which
# the settings' deny rules read. The same for each flavor, so none reads
# another's login. A folder covers all below it.
#
# agy ignores a rule with `~`, `$HOME` or a glob, without a word. So each path is
# absolute, and the launcher fills in @HOME@. The intent is that of
# backends/claude-code/deny.nix, but for ~/.ssh: whole here, as `id_*` is a glob.
{
  lib,
  # The names of this backend's flavors.
  flavorNames,
  # { claudeConfigDirs; opencodeNames; }: the folders and names of the other
  # backends' flavors, all this list needs of them.
  otherFlavors,
}:

let
  # The login of agy and the tokens it writes beside it.
  tokens = [
    "antigravity-oauth-token"
    "antigravity-oauth-token-unified"
    "antigravity-oauth-token-unified-session"
    "mcp_oauth_tokens.json"
  ];
  tokensIn = folder: map (token: "${folder}/${token}") tokens;

  # Several flavors share ~/.claude.
  claudeConfigDirs = lib.unique (
    map (lib.replaceStrings [ "~/" ] [ "@HOME@/" ]) otherFlavors.claudeConfigDirs
  );
in
[
  "@HOME@/.ssh"
  "/run/secrets"
]
# A .claude.json holds the keys of its MCP servers. Claude Code keeps it in the
# home where no config folder is set.
++ [ "@HOME@/.claude.json" ]
++ lib.concatMap (configDir: [
  "${configDir}/.credentials.json"
  "${configDir}/.claude.json"
]) claudeConfigDirs
# Where backends/opencode/launch.sh puts OpenCode's data. The whole folder: the
# logins are in its database, whose journal files hold them too, and in an older
# auth.json.
++ map (name: "@HOME@/.${name}/data/opencode") otherFlavors.opencodeNames
# The user's own OpenCode, outside the harness.
++ [ "@HOME@/.local/share/opencode" ]
++ lib.concatMap (name: tokensIn "@HOME@/.${name}/state") flavorNames
# The local address and token of each agy that runs, which hooks/env.sh saves.
++ map (name: "@HOME@/.${name}/xdg-state/kategory-antigravity/addresses") flavorNames
# The user's own agy, outside the harness.
++ tokensIn "@HOME@/.gemini/antigravity-cli"
