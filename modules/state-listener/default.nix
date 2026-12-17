# A Home Manager module that keeps `state listener` running as the systemd
# user unit `state-listener.service`. The unit name is a stable contract:
# a host orders its sessions after it with `Wants=`/`After=`.
# `packages` is the providing flake's `packages`, so the module needs no
# `inputs`.
{ packages }:
{
  config,
  lib,
  pkgs,
  ...
}:
let
  cfg = config.services.state-listener;
in
{
  _class = "homeManager";

  options.services.state-listener = {
    enable = lib.mkEnableOption "the `state listener` usage listener as a systemd user unit";
    package = lib.mkPackageOption packages.${pkgs.stdenv.hostPlatform.system} "state" {
      pkgsText = "kategory.packages.\${pkgs.stdenv.hostPlatform.system}";
    };
  };

  config = lib.mkIf cfg.enable {
    # Home Manager drops systemd units on darwin silently: fail loudly instead.
    assertions = [
      (lib.hm.assertions.assertPlatform "services.state-listener" pkgs lib.platforms.linux)
    ];

    systemd.user.services.state-listener = {
      # No port literal: the listener's own default is the one source.
      Unit.Description = "Claude Code usage listener (state)";
      Service = {
        Type = "exec";
        ExecStart = "${lib.getExe cfg.package} listener";
        # The listener exits 0 after idling, so restart on every exit.
        Restart = "always";
        RestartSec = 5;
      };
      Install.WantedBy = [ "default.target" ];
    };
  };
}
