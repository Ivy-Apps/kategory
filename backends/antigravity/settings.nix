# agy's settings, as a value for its settings.json, and the environment its
# launcher adds. The launcher fills in @HOME@: see secret-paths.nix, which
# `secretPaths` comes from.
#
# No `modelProvider`: a Google login needs none.
{ lib, secretPaths }:

let
  # agy's `.*` spans one word, so a push to main needs one rule per number of
  # words before the branch and after it, such as a last `--force`. The intent is
  # that of backends/claude-code/deny.nix: `main`, `main:<dst>` and `<src>:main`,
  # not a branch like `maintenance`. These rules are a second layer: the guard on
  # shell commands comes with the hooks.
  pushToMain =
    lib.mapCartesianProduct
      (
        { before, after }:
        "command(regex:git push${words before} [+]?(.*:)?(refs/heads/)?main(:.*)?${words after})"
      )
      {
        before = lib.range 1 8;
        after = lib.range 0 2;
      };
  words = count: lib.concatStrings (lib.replicate count " .*");

  # A read rule stops a write and an edit of the path too.
  secrets = map (path: "read_file(${path})") secretPaths;
in
{
  settings = {
    toolPermission = "always-proceed";
    enableTerminalSandbox = false;
    permissions = {
      allow = [
        "read_file(/)"
        "write_file(/)"
        "command(*)"
      ];
      deny = pushToMain ++ secrets;
    };
  };

  # Nix pins the version. agy has no settings key for this.
  launchEnv.AGY_CLI_DISABLE_AUTO_UPDATE = "1";
}
