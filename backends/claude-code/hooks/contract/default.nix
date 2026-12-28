# The hook contract probes (probe.py) against the pinned Claude Code, so a bump
# PR probes the version it pins before anyone installs it.
# - `check vocabulary`: the offline probe as a flake check. The Nix sandbox
#   gives it a writable home and a loopback port, and no managed settings
#   refuse the mock there. Its `observed` is the run's record, which
#   `just probe-agents-hooks --update` copies into snapshot.json.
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
  # run's telemetry.
  check =
    { vocabulary, state }:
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
      };
      passthru = { inherit observed; };
    } "bash ${./check.sh} compare";

  runner = shellCheck.writeShellApplication {
    name = "probe-agents-hooks";
    runtimeInputs = [ claude-code ];
    text = ''exec ${python} ${src}/probe.py "$@"'';
  };
}
