# secret-paths.nix' list as the shared secret guard takes it. That guard blocks a
# shell command that names a listed path's folder, anywhere in its text, or its
# last part as a word. The list as it is would block the whole home, the folder
# of ~/.ssh. So one of the two parts becomes a name that no command holds:
#
# - a last part that no other command says, such as `.ssh`, is matched as a word,
#   whatever folder the command names before it;
# - a plain word, such as `opencode`, would block a command that only runs the
#   program. There the whole path is matched as the folder. It starts after the
#   home, as a command may say `~` or `$HOME`.
#
# Not caught: a command that reads a whole parent folder and names no listed part,
# such as `grep -r` over ~/.antigravity-kategory/state or a `cat` of its `*`, which
# prints agy's login. The guard cannot tell the folder from what is below it, and
# agents read state/brain.
{ lib }:

let
  guardPaths = secretPaths: lib.unique (map guardPath secretPaths);

  guardPath =
    path:
    let
      name = baseNameOf path;
    in
    if isPlainWord name then "${lib.removePrefix "@HOME@" path}/${unused}" else "/${unused}/${name}";

  isPlainWord = name: builtins.match "[[:alpha:]]+" name != null;
  unused = "kategory-any";

  # Laws: a made-up list, then each real path.
  check =
    secretPaths:
    let
      mapped = guardPaths secretPaths;
      # What the guard looks for in a command: a folder's text, a last part.
      folders = map dirOf mapped;
      names = map baseNameOf mapped;
      harmless = [
        "@HOME@/project"
        "@HOME@/.claude/skills"
        "@HOME@/.antigravity-kategory/state/brain"
        "@HOME@/.config/opencode"
        "/run/user"
      ];
    in
    assert lib.assertMsg (
      guardPaths [
        "@HOME@/.ssh"
        "/run/secrets"
        "@HOME@/.a/token-file"
        "@HOME@/.b/token-file"
        "@HOME@/.c/data/opencode"
      ] == [
        "/kategory-any/.ssh"
        "/run/secrets/kategory-any"
        "/kategory-any/token-file"
        "/.c/data/opencode/kategory-any"
      ]
    ) "secret-guard-paths: not what the made-up list maps to";
    assert lib.all (
      path:
      lib.assertMsg (
        lib.elem (baseNameOf path) names || lib.any (folder: lib.hasSuffix folder path) folders
      ) "secret-guard-paths: ${path} is not guarded"
    ) secretPaths;
    assert lib.all (
      path:
      lib.assertMsg (
        !lib.elem (baseNameOf path) names && !lib.any (folder: lib.hasInfix folder path) folders
      ) "secret-guard-paths: ${path} is no secret and is guarded"
    ) harmless;
    true;
in
{
  inherit guardPaths check;
}
