# agy's settings, as a value for its settings.json, and the environment its
# launcher adds. The launcher fills in @HOME@ (launch/settings.jq): see
# secret-paths.nix, which `secretPaths` comes from.
#
# No `modelProvider`: a Google login needs none.
{ lib, secretPaths }:

let
  # The intent is that of backends/claude-code/deny.nix: `main`, `main:<dst>` and
  # `<src>:main`, not a branch like `maintenance`. No hook guards a push. Word
  # rules catch the ordinary forms of a push, not every way a shell can spell
  # one: they stop an accident, not intent. GitHub's branch protection is the
  # real gate.
  #
  # agy matches a rule word by word, each word whole, against the first words of a
  # command. So a push needs one rule per number of words before `push` and before
  # the branch. A command with a `$(...)` it matches as one text, and the whole of
  # it: `pushToMainInText` is for these.
  pushToMain =
    lib.mapCartesianProduct
      (
        {
          runner,
          options,
          before,
        }:
        "command(regex:${runner}git${optionWords options} push${words before} ${main})"
      )
      {
        runner = runners;
        options = lib.range 0 6;
        before = lib.range 1 8;
      };
  # The script of a `bash -c` is one word to agy.
  pushToMainInScript =
    lib.mapCartesianProduct
      (
        { runner, options }:
        "command(regex:${runner}(bash|sh)${optionWords options} -[a-z]*c ${any}${pushInText})"
      )
      {
        runner = runners;
        options = lib.range 0 4;
      };
  # A bare `(` starts none: a commit message may quote a push in parentheses.
  pushToMainInText = "command(regex:(${any}([;&|]|[$][(])[[:space:]]*)?${pushInText})";

  # What a command may stand behind.
  runners = [
    ""
  ]
  ++ map (shell: "nix develop${shell} (-c|--command) ") [
    ""
    (words 1)
  ];
  # The first word is an option, the rest any: a value looks like all else. So
  # `git -C <repo> stash push -- main` is denied too, which is rare.
  optionWords = count: lib.optionalString (count > 0) " -${word}${words (count - 1)}";
  words = count: lib.concatStrings (lib.replicate count " ${word}");
  # Not past the end of a command: in one text a later one may name main.
  word = "[^;&|[:cntrl:]]*";
  main = "[+]?([^[:space:]]*:)?(refs/heads/)?main(:[^[:space:]]*)?";

  # A push to main anywhere in a text, up to the text's end. No space in it, which
  # would end agy's word, and `[[:space:]]`, not `\s`: check.nix reads the rules
  # with builtins.match. The two halves of `any` share no character, else a match
  # that fails takes exponential time there.
  any = "([[:space:]]|[^[:space:]])*";
  pushInText =
    let
      blank = "[[:blank:]]+";
      part = "[^;&|[:space:]]";
      option = "-${part}*${blank}([^-;&|[:space:]]${part}*${blank})?";
      quote = "[\"']?";
    in
    "git${blank}(${option})*push${blank}(${part}+${blank})+${quote}${main}${quote}([[:space:];&|)]${any})?";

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
      deny = pushToMain ++ pushToMainInScript ++ [ pushToMainInText ] ++ secrets;
    };
  };

  # agy has no settings key for these.
  launchEnv = {
    # Nix pins the version.
    AGY_CLI_DISABLE_AUTO_UPDATE = "1";
    # The login in agy's state folder, where secret-paths.nix guards it, not in the
    # machine's keyring.
    AGY_CLI_FORCE_FILE_TOKEN_STORAGE = "1";
  };
}
