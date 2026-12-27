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
  # olog's (programs/olog), the same.
  ologDev,
  # The Haskell library search (programs/haskell).
  hoogle,
  # The installed `state`, which python-tests builds a real run store with.
  state,
  # The fake GitHub, which python-tests posts reviews to.
  fakeGh,
  # Files the repository's own Python tests read besides the ones python.nix
  # names, such as the TypeScript files mutation-targets.toml lists.
  extraFiles ? [ ],
  # The repository's own writeShellApplication derivations, for shell-embedded.
  extraEmbedded ? [ ],
  # Directories whose bats suites a check of their own runs.
  ownSuites ? [ ],
}:
import ./shell.nix {
  inherit
    pkgs
    root
    claude
    state
    extraEmbedded
    ownSuites
    ;
  # The fragment list load.bats assembles the Claude wrapper from.
  extraSuiteFiles = [
    (pkgs.lib.fileset.fileFilter (file: file.name == "fragments") (root + "/programs/claude-code"))
  ];
}
// import ./ts.nix { inherit pkgs root; }
// import ./python.nix {
  inherit
    pkgs
    root
    claude
    opencode
    guards
    state
    fakeGh
    extraFiles
    ;
}
// import ./haskell.nix {
  inherit
    pkgs
    kernelDev
    ologDev
    hoogle
    ;
}
