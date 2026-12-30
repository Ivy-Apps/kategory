{
  root,
  pkgs,
  inputs,
  lib ? pkgs.lib,
  # `{ local, factory }` profile lists: see frontend. No OpenCode
  # flavor reads `factory`.
  profiles ? { },
}:

let
  agents = import "${root}/adapters/agents.nix" {
    inherit
      root
      pkgs
      inputs
      lib
      profiles
      ;
  };
  harnessDryRun = import "${root}/adapters/harness-dry-run.nix" { inherit root pkgs inputs; };
  # The pr-review workflow's loop, for checks.opencode-headless's resume.
  inherit
    (import "${root}/apps/pr-review" {
      inherit pkgs;
      inherit (agents) state;
    })
    reviewLoop
    ;
  # The review it runs is the backend's, whose check runs it.
  evalTrial = harnessDryRun.evalTrial {
    inherit (opencode) reviewOffline;
    inherit reviewLoop;
    inherit (agents) state;
    client = pinned.version;
  };
  pinned = inputs.llm-agents-opencode.packages.${pkgs.stdenv.hostPlatform.system}.opencode;
  opencode = import "${root}/backends/opencode" {
    inherit
      pkgs
      lib
      agents
      reviewLoop
      evalTrial
      ;
    opencode = pinned;
    inherit (harnessDryRun) reviewerPairs;
    dryRunGh = harnessDryRun.gh;
  };
in
opencode // { inherit evalTrial; }
