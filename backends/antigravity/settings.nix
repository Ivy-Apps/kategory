# agy's settings, as a value for its settings.json, and the environment its
# launcher adds. The launcher fills in @HOME@: see secret-paths.nix, which
# `secretPaths` comes from.
#
# No `modelProvider`: a Google login needs none.
{ lib, secretPaths }:

let
  # agy matches a rule word by word, each word whole. So a push to main needs one
  # rule per number of words of git's own options before `push`, before the branch
  # and after it, such as a last `--force`. Any options count, up to 6 words: three
  # with a value each. A push after more is not denied. The intent is that of
  # backends/claude-code/deny.nix: `main`, `main:<dst>` and `<src>:main`, not a
  # branch like `maintenance`. No hook guards a push, so these rules are all
  # there is: they stop an accident, not intent.
  pushToMain =
    lib.mapCartesianProduct
      (
        {
          options,
          before,
          after,
        }:
        "command(regex:git${gitOptions options} push${words before} ${main}${words after})"
      )
      {
        options = lib.range 0 6;
        before = lib.range 1 8;
        after = lib.range 0 2;
      };
  # The first word is an option, the rest any: a value looks like all else. So
  # `git -C <repo> stash push -- main` is denied too, which is rare.
  gitOptions = count: lib.optionalString (count > 0) " -.*${words (count - 1)}";
  words = count: lib.concatStrings (lib.replicate count " .*");
  main = "[+]?([^[:space:]]*:)?(refs/heads/)?main(:[^[:space:]]*)?";

  # The script of a `bash -c` is one word to agy, so it needs a rule of its own,
  # with no space in the pattern. `[[:space:]]` and not `\s`: check.nix reads the
  # rules with builtins.match. The push ends at a `;`, `&`, `|` or new line, so a
  # later command may name main.
  pushToMainInScript =
    let
      any = "(.|[[:space:]])*";
      blank = "[[:blank:]]+";
      options = "((-[cC]${blank}[^[:space:]]+|--no-pager)${blank})*";
      before = "([^;&|[:space:]]+${blank})+";
    in
    "command(regex:(bash|sh) -[a-z]*c ${any}git${blank}${options}push${blank}${before}${main}([[:space:];&|)]${any})?)";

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
      deny = pushToMain ++ [ pushToMainInScript ] ++ secrets;
    };
  };

  # Nix pins the version. agy has no settings key for this.
  launchEnv.AGY_CLI_DISABLE_AUTO_UPDATE = "1";
}
