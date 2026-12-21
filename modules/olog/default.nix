# A Home Manager module that keeps `olog serve` running as the systemd user
# unit `olog.service`: it serves published ologs at `/olog/` and
# `/olog/<slug>.svg` on `address`, loopback unless the host opens it.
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
  cfg = config.services.olog;
in
{
  _class = "homeManager";

  options.services.olog = {
    enable = lib.mkEnableOption "the `olog serve` olog server as a systemd user unit";
    address = lib.mkOption {
      type = lib.types.str;
      default = "127.0.0.1";
      example = "0.0.0.0";
      description = ''
        The IPv4 address `olog serve` listens on. The server has no auth:
        set an address other machines reach, such as `0.0.0.0` or a tailnet
        address, only where the firewall keeps the port to trusted ones.
      '';
    };
    package = lib.mkPackageOption packages.${pkgs.stdenv.hostPlatform.system} "olog" {
      pkgsText = "kategory.packages.\${pkgs.stdenv.hostPlatform.system}";
    };
  };

  config = lib.mkIf cfg.enable {
    # Home Manager drops systemd units on darwin silently: fail loudly instead.
    assertions = [
      (lib.hm.assertions.assertPlatform "services.olog" pkgs lib.platforms.linux)
    ];

    systemd.user.services.olog = {
      # No port literal: `olog serve`'s own default is the one source.
      Unit.Description = "olog server";
      Service = {
        Type = "exec";
        ExecStart = "${lib.getExe cfg.package} serve --host ${cfg.address}";
        # The server never exits on its own: any exit is a failure.
        Restart = "on-failure";
        RestartSec = 5;
      };
      Install.WantedBy = [ "default.target" ];
    };
  };
}
