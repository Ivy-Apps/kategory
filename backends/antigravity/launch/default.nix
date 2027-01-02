# The launcher of one flavor, a program of the flavor's name: launch.sh, which
# hands over to supervise.py. `configDir` is an argument of its own, so a check
# can start a broken one.
{
  pkgs,
  lib,
  # Forced by the launcher's own build only.
  agy,
  # agent_hook.py as a Python library, from frontend.
  agentHook,
  # ../hooks/adapter.nix's `modules`.
  hookModules,
}:
{
  name,
  leadName,
  launchEnv,
  # The folded profile's packages for PATH.
  runtime,
  # In seconds, from ../hooks: how long the first hook may take.
  firstAnswer,
  # Whether a person is at the terminal: then agy is started again when its
  # hooks do not run, the phone can join, and a full lead hands over by itself.
  interactive,
}:
configDir:

let
  shellCheck = import ../../../tools/shell-check { inherit pkgs; };

  # The supervisor's limits: `runs` in all, the rest in seconds.
  watch = rec {
    runs = if interactive then 4 else 1;
    # What agy may take to come up. Only `longest` counts it.
    start = 10;
    inherit firstAnswer;
    # From the TERM to the KILL.
    grace = 5;
    # When a launch with dead hooks has ended at the latest. The relay waits longer.
    longest = runs * (start + firstAnswer + grace);
  };

  # A new session with dead hooks has ended before the relay gives up on it.
  relay = import ../relay {
    inherit pkgs lib;
    bindSeconds = watch.longest + 60;
  };

  json = fileName: value: pkgs.writeText fileName (builtins.toJSON value);
in
shellCheck.writeShellApplication {
  inherit name;
  runtimeInputs =
    runtime
    ++ [
      agy
      pkgs.gh
      pkgs.git
      pkgs.jq
      pkgs.ripgrep
      pkgs.coreutils
      pkgs.python3
    ]
    ++ lib.optional interactive relay;
  runtimeEnv = launchEnv // {
    AGENT_CONTEXT_LIMITS = json "antigravity-context-limits.json" (import ../context-limits.nix);
  };
  text = lib.concatLines [
    (lib.toShellVars {
      kategory_dir = ".${name}";
      config = "${configDir}";
      # The hash of its store path.
      build_id = builtins.substring 0 32 (
        baseNameOf (builtins.unsafeDiscardStringContext "${configDir}")
      );
      lead = leadName;
      interactive = lib.boolToString interactive;
      inherit (watch) runs grace;
      first_answer = watch.firstAnswer;
      settings_filter = "${./settings.jq}";
      onboarding = json "onboarding.json" { onboardingComplete = true; };
      # By path: on PATH, an agent's shells would get them too, and this Nix
      # instead of the host's.
      nix_store = lib.getExe' pkgs.nix "nix-store";
      keyed_json_update = lib.getExe (import ../../../tools/keyed-json { inherit pkgs; });
      inherit
        (import ./programs.nix {
          inherit
            pkgs
            lib
            agentHook
            hookModules
            ;
        })
        python
        programs
        ;
    })
    (shellCheck.fragment ./launch.sh)
  ];
  passthru = { inherit configDir watch relay; };
}
