# The Haskell kernel in programs/agents/kernel, the repo's only Haskell. Its
# checks and runners come from programs/haskell through the agents' entry point.
{
  pkgs,
  kernelDev,
}:
{
  # The hspec unit, e2e and upgrader suites, each run from the one kernel
  # build that compiles them all: the installed kernel skips them.
  haskell-tests = kernelDev.tests.test;
  haskell-e2e = kernelDev.tests.e2e;
  haskell-upgrader = kernelDev.tests.upgrader;

  # hlint, fourmolu and cabal-fmt, as `nix run .#kernel-lint -- --full` runs
  # them: the sandbox has no git, so the runner lints every file. The
  # format half repeats `just format --ci`, so a miss shows in this job too.
  haskell-lint = kernelDev.lint;

  # cabal's offline plan of the kernel, as the cabal runners make it.
  haskell-solver = kernelDev.solver;

  # The runners' shellcheck, which only building them runs.
  haskell-runners = pkgs.linkFarmFromDrvs "haskell-runners" kernelDev.scripts;
}
