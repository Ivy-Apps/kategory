# Checks grouped by technology: a flat attrset of `<tech>-<kind>` derivations,
# since `checks.<system>.<name>` must be a derivation and cannot nest. The prefix
# is the group `just tech <tech>` builds. None may touch a host, so a group
# evaluates in seconds. See docs/adr/0009-tech-checks.md.
{
  pkgs,
  # The repository checked, from its flake.nix (`./.`).
  root,
  claude,
  # OpenCode's hook adapter, which python-tests runs end to end.
  opencode,
  # The guards, which python-tests runs end to end.
  guards,
  # The Haskell kernel's dev tooling and checks (programs/haskell).
  kernelDev,
  # The installed `state`, which python-tests builds a real run store with.
  state,
  # The fake GitHub, which python-tests posts reviews to.
  fakeGh,
}:
import ./shell.nix {
  inherit
    pkgs
    root
    claude
    state
    ;
  # The fragment list load.bats assembles the Claude wrapper from.
  extraSuiteFiles = [
    (pkgs.lib.fileset.fileFilter (file: file.name == "fragments") (root + "/programs/claude-code"))
  ];
}
// import ./ts.nix { inherit pkgs; }
// import ./python.nix {
  inherit
    pkgs
    root
    claude
    opencode
    guards
    state
    fakeGh
    ;
  # The TypeScript files mutation-targets.toml names, which test_mutation_diff.py
  # checks exist. Read from the table so the two cannot drift. The table is
  # optional: a repo with no TypeScript has none.
  extraFiles =
    let
      typescript = (pkgs.lib.importTOML (root + "/mutation-targets.toml")).typescript or null;
    in
    if typescript == null then
      [ ]
    else
      map (file: root + "/${typescript.root}/${file}") (typescript.files ++ [ "package.json" ]);
}
// import ./haskell.nix { inherit pkgs kernelDev; }
