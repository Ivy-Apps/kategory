# The deep-security references a reviewer reads, in the order a brief lists
# them, each with when to read it. The kernel's deep blockers brief and every
# verifier brief name them by store path (kernel/default.nix's
# STATE_DEEP_SECURITY, flows/steps.nix's verify task): never a path in the
# agent's home config, which the kernel must not print. This file ships in the
# skill folder, whose build refuses any text naming that home path.
#
# `text` is the rendered lines, `file` the same text in the store, `check`
# the laws of the set check below.
{ lib }:
let
  references = [
    {
      file = ./references/common-attacks.md;
      when = "always, first";
    }
    {
      file = ./references/ci-security.md;
      when = "the diff touches CI: workflows, actions, scripts CI runs, or flake inputs while a workflow holds push credentials";
    }
    {
      file = ./references/auth.md;
      when = "the diff touches authentication, authorization, sessions, tokens, OAuth or OIDC, CSRF or CORS, or adds a route";
    }
    {
      file = ./references/database.md;
      when = "the diff touches migrations, schemas, models, SQL or raw queries";
    }
    {
      file = ./references/secrets.md;
      when = "the diff touches secrets, `.env` files, sops, Dockerfiles or environment variables";
    }
  ];

  # In the folder but no security reference: the regressions reviewer's.
  outside = [ "api-standards.md" ];

  # The entries, once the folder's references and the listed ones are the
  # same set: a listed file the folder lacks, or a reference the list lacks,
  # throws naming it.
  checked =
    entries:
    let
      listed = map (entry: baseNameOf entry.file) entries;
      present = lib.subtractLists outside (
        lib.attrNames (
          lib.filterAttrs (name: type: type == "regular" && lib.hasSuffix ".md" name) (
            builtins.readDir ./references
          )
        )
      );
      missing = lib.subtractLists present listed;
      unlisted = lib.subtractLists listed present;
    in
    assert lib.assertMsg (missing == [ ] && unlisted == [ ])
      "deep-security/references.nix: listed but not in references/: [${toString missing}]; in references/ but not listed: [${toString unlisted}]";
    entries;

  render =
    entries: lib.concatMapStringsSep "\n" (entry: "- ${entry.file} - ${entry.when}") (checked entries);

  text = render references;

  check =
    let
      throws = import ../../../lib/throws.nix;
    in
    assert lib.assertMsg (!throws text) "deep-security references: the list as written is refused";
    assert lib.assertMsg (throws (
      render (
        references
        ++ [
          {
            # A string, not a path: a path to a missing file throws by itself.
            file = "missing.md";
            when = "never";
          }
        ]
      )
    )) "deep-security references: a listed file the folder lacks passed";
    assert lib.assertMsg (throws (
      render (lib.tail references)
    )) "deep-security references: a reference the list lacks passed";
    builtins.toFile "deep-security-references-check" "";
in
{
  inherit text check;
  file = builtins.toFile "deep-security-references" text;
}
