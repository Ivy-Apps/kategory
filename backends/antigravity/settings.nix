# agy's settings for the flavor `name`, as a value for its settings.json, and
# the environment its launcher adds. The launcher fills in @HOME@: see
# secret-paths.nix.
#
# No `modelProvider`: a Google login needs none.
{ lib, name }:

let
  # agy's `.*` spans one word, so a push to main needs one rule per number of
  # words between `push` and the branch. The intent is that of
  # backends/claude-code/deny.nix: `main`, `main:<dst>` and `<src>:main`, not a
  # branch like `maintenance`. As there, `git push main` passes. More than eight
  # words, `git -C <dir> push` and `bash -c` pass too: rules see the plain
  # command alone.
  pushToMain = map (
    words:
    "command(regex:git push${lib.concatStrings (lib.replicate words " .*")} [+]?(.*:)?(refs/heads/)?main(:.*)?)"
  ) (lib.range 1 8);

  # A read rule stops a write and an edit of the path too.
  secrets = map (path: "read_file(${path})") (import ./secret-paths.nix name);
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
