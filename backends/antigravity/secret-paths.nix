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
  # { claude-code; opencode; }, each backend's `flavors`.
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
    map (flavor: lib.replaceStrings [ "~/" ] [ "@HOME@/" ] flavor.configDir) (
      lib.attrValues otherFlavors.claude-code
    )
  );
in
[
  "@HOME@/.ssh"
  "/run/secrets"
]
++ map (configDir: "${configDir}/.credentials.json") claudeConfigDirs
# Where backends/opencode/launch.sh puts OpenCode's data. The whole folder: the
# logins are in its database, whose journal files hold them too, and in an older
# auth.json.
++ map (name: "@HOME@/.${name}/data/opencode") (lib.attrNames otherFlavors.opencode)
++ lib.concatMap (name: tokensIn "@HOME@/.${name}/state") flavorNames
# The user's own agy, outside the harness.
++ tokensIn "@HOME@/.gemini/antigravity-cli"
