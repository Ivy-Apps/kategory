{ pkgs }:
{
  # Every tool the checks run, for the dev shell.
  tools = import ./tools.nix { inherit pkgs; };

  # treefmt, for `nix fmt`.
  formatter = import ./formatter.nix { inherit pkgs; };

  # Checks grouped by technology: a flat attrset of `<tech>-<kind>` derivations,
  # since `checks.<system>.<name>` must be a derivation and cannot nest. The prefix
  # is the group `just tech <tech>` builds. None may touch a host, so a group
  # evaluates in seconds. See docs/adr/0009-tech-checks.md.
  checks =
    {
      # The repository checked, from its flake.nix (`./.`).
      root,
      claude,
      # OpenCode's hook adapter, which python-tests runs end to end.
      opencode,
      # The guards, which python-tests runs end to end.
      guards,
      # The Haskell kernel's dev tooling and checks (tools/haskell).
      kernelDev,
      # olog's (apps/olog), the same.
      ologDev,
      # agent-context's (apps/agent-context), the same.
      contextDev,
      # same-kernel's (apps/same-kernel), the same. Read on Linux only.
      sameKernelDev,
      # The Haskell library search (tools/haskell).
      hoogle,
      # The installed `state`, which python-tests builds a real run store with.
      state,
      # The dry run's scripts, for shell-embedded, and its fake GitHub, which
      # python-tests posts reviews to.
      harnessDryRun,
      # The TypeScript project the ts checks run on.
      typescript,
      # Files the repository's own Python tests read besides the ones python.nix
      # names, such as the TypeScript files mutation-targets.toml lists.
      extraFiles ? [ ],
      # The repository's own writeShellApplication derivations, for shell-embedded.
      extraEmbedded ? [ ],
      # Bats suites, or directories of them, that a check of their own runs.
      ownSuites ? [ ],
    }:
    import ./shell.nix {
      inherit
        pkgs
        root
        claude
        harnessDryRun
        state
        extraEmbedded
        ownSuites
        ;
      extraSuiteFiles = [
        # load.bats assembles the Claude wrapper from it.
        claude.fragments
        # ghc-capped.bats hands the wrapper its startup script.
        (pkgs.lib.fileset.fileFilter (file: file.hasExt "ghci") root)
      ];
    }
    // import ./ts.nix { inherit pkgs root typescript; }
    // import ./python.nix {
      inherit
        pkgs
        root
        claude
        opencode
        guards
        state
        extraFiles
        ;
      fakeGh = harnessDryRun.gh;
    }
    // import ./haskell.nix {
      inherit
        pkgs
        kernelDev
        ologDev
        contextDev
        sameKernelDev
        hoogle
        ;
    };
}
