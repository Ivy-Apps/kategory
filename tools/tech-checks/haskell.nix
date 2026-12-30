# The repo's Haskell packages: the kernel in kernel/, olog in apps/olog and
# agent-context in apps/agent-context and same-kernel in apps/same-kernel. Their
# checks and runners come from tools/haskell.
{
  pkgs,
  kernelDev,
  ologDev,
  contextDev,
  sameKernelDev,
  # The search over the dependencies of every package but same-kernel (tools/haskell).
  hoogle,
}:
let
  # One package's checks, each name starting with `prefix`.
  checksOf =
    prefix: dev:
    {
      # The hspec unit suite and every other one (`<prefix>-e2e`), which runs
      # as a part per spec file. All run from the one package build that
      # compiles them: the installed package skips them.
      "${prefix}-tests" = dev.tests.test;

      # hlint, fourmolu, cabal-fmt and typos, as
      # `nix run .#<name>-lint -- --full` runs them: the sandbox has no git, so the runner lints every file.
      # The format half repeats `just format --ci`, so a miss shows in this
      # job too.
      "${prefix}-lint" = dev.lint;

      # cabal's offline plan of the package, as the cabal runners make it.
      "${prefix}-solver" = dev.solver;

      # The runners' shellcheck, which only building them runs.
      "${prefix}-runners" = pkgs.linkFarmFromDrvs "${prefix}-runners" dev.scripts;
    }
    // pkgs.lib.mapAttrs' (key: check: {
      name = "${prefix}-${key}";
      value = check;
    }) (removeAttrs dev.tests [ "test" ]);
in
# `haskell-` first in every name: `just tech haskell` and CI's tech matrix
# build the checks by that prefix.
checksOf "haskell" kernelDev
// checksOf "haskell-olog" ologDev
// checksOf "haskell-agent-context" contextDev
# Linux only, as bubblewrap is. Its e2e suite is no check: GitHub's runner
# refuses bubblewrap inside a Nix build. `nix run .#same-kernel-e2e` runs it.
// pkgs.lib.optionalAttrs pkgs.stdenv.isLinux (
  removeAttrs (checksOf "haskell-same-kernel" sameKernelDev) [ "haskell-same-kernel-e2e" ]
)
// {
  # It finds by type and by name with no network, which the sandbox lacks.
  # hspec documents `shouldBe` only in its dependency hspec-expectations.
  haskell-hoogle = pkgs.runCommand "haskell-hoogle" { nativeBuildInputs = [ hoogle ]; } ''
    hoogle "(a -> m b) -> (b -> m c) -> a -> m c" | grep -F '(>=>) ::'
    hoogle shouldBe | grep -F 'shouldBe ::'
    touch "$out"
  '';
}
