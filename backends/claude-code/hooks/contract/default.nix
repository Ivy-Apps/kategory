# The hook contract probes (probe.py) and the captures of what every agent
# receives (capture.py) against the pinned Claude Code, so a bump
# PR probes the version it pins before anyone installs it.
# - `check vocabulary`: the offline probe as a flake check. The Nix sandbox
#   gives it a writable home and a loopback port, and no managed settings
#   refuse the mock there. Its `observed` is the run's record, which
#   `just probe-agents-hooks --update` copies into snapshot.json.
# - `captures`: the first request of every role, lead and flow skill, as
#   `<flavor>/<name>.json`.
# - `runner`: `--live` and `--record`, which need the person's login.
{ pkgs, claude-code }:
let
  inherit (pkgs) lib;
  shellCheck = import ../../../../tools/shell-check { inherit pkgs; };
  python = lib.getExe pkgs.python3;

  # probe.py imports the modules beside it, and so do the hooks it registers.
  src = lib.fileset.toSource {
    root = ./.;
    fileset = lib.fileset.unions [
      ./probe.py
      ./capture.py
      ./client.py
      ./live.py
      ./model.py
    ];
  };

  # check.sh's inputs, shared by its two modes.
  probeEnv = {
    inherit python;
    probe = "${src}/probe.py";
  };
in
{
  # `vocabulary`: the hook vocabulary frontend exposes as
  # `hooks.vocabulary`. `state`: its kernel, whose `state listener` takes the
  # run's telemetry. `captures`: named so CI builds them with the check.
  check =
    {
      vocabulary,
      state,
      captures,
    }:
    let
      # The recording hook on every vocabulary event and every tool, through
      # the shipped withHooks: the probe sees each Claude event our hooks
      # register, with their matchers and timeouts. The shipped telemetry env
      # too, its endpoint the probe repoints at its own listener.
      hookSettings = import ../../codegen/hooks.nix {
        inherit lib;
        inherit (vocabulary) sources;
      };
      settings = pkgs.writeText "probe-agents-hooks-settings.json" (
        builtins.toJSON (
          hookSettings.withHooks
            {
              type = "command";
              command = "${python} ${src}/probe.py hook";
            }
            (lib.genAttrs vocabulary.events (_: [ { tools = null; } ]))
            { inherit (import ../../telemetry.nix) env; }
        )
      );

      observed = pkgs.runCommand "probe-agents-hooks-observed" {
        nativeBuildInputs = [
          claude-code
          state
        ];
        env = probeEnv // {
          settings = "${settings}";
        };
      } "bash ${./check.sh} record";
    in
    pkgs.runCommand "probe-agents-hooks" {
      nativeBuildInputs = [ claude-code ];
      env = probeEnv // {
        snapshot = "${./snapshot.json}";
        observed = "${observed}";
        captures = "${captures}";
      };
      passthru = { inherit observed; };
    } "bash ${./check.sh} compare";

  # From the frontend: `installed`, the manifest's; `leads`, each flow's lead;
  # `fuelSkills`, the file whose folder names a lead's skill or role.
  captures =
    {
      installed,
      leads,
      fuelSkills,
      roleSources,
      foldTargets,
      kategory,
      factory,
    }:
    let
      home = import ../../codegen/home.nix { inherit lib; };
      # claude-factory's wrapper links no agents: its host's Home Manager does.
      agentsFarm = pkgs.linkFarm "capture-claude-agents" (foldTargets (home.roles roleSources));
      leadNames = lib.unique (lib.attrValues leads);
      skillOf = lead: baseNameOf (dirOf fuelSkills.${lead});
      namesIn =
        files:
        let
          contexts = lib.catAttrs "context" (lib.attrValues files);
          roles = map (lib.removePrefix "role/") (lib.filter (lib.hasPrefix "role/") contexts);
          skills = lib.filter (skill: lib.elem "skill/${skill}" contexts) (map skillOf leadNames);
          unknown = lib.filter (lead: !(lib.elem lead roles || lib.elem (skillOf lead) skills)) leadNames;
        in
        lib.throwIf (unknown != [ ])
          "capture-claude: a flow's lead is neither an installed role nor an installed skill: ${toString unknown}"
          {
            inherit roles skills;
            leads = lib.intersectLists leadNames roles;
          };
      config = pkgs.writeText "capture-claude.json" (
        builtins.toJSON (
          lib.mapAttrs (flavor: host: host // namesIn installed.${flavor}.files) {
            claude-kategory = {
              program = lib.getExe kategory;
              links = { };
            };
            claude-factory = {
              program = lib.getExe factory;
              links.${home.agentsDir} = "${agentsFarm}/${home.agentsDir}";
            };
          }
        )
      );
    in
    pkgs.runCommand "capture-claude" {
      nativeBuildInputs = [ pkgs.git ];
    } "${python} ${src}/capture.py ${config} $out";

  runner = shellCheck.writeShellApplication {
    name = "probe-agents-hooks";
    runtimeInputs = [ claude-code ];
    text = ''exec ${python} ${src}/probe.py "$@"'';
  };
}
