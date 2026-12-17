# `module` in a real Home Manager configuration: the generated unit file
# holds the unit spec line for line, a config without `enable` gets no unit,
# and enabling it on darwin fails its platform assertion. It proves the unit
# file, not a running unit: the sandbox has no systemd user session.
{
  pkgs,
  darwinPkgs,
  homeManagerConfiguration,
  module,
  state,
}:
let
  inherit (pkgs) lib;
  hm =
    hmPkgs: enable:
    homeManagerConfiguration {
      pkgs = hmPkgs;
      modules = [
        module
        {
          home = {
            username = "u";
            homeDirectory = if hmPkgs.stdenv.isDarwin then "/Users/u" else "/home/u";
            stateVersion = "26.05";
          };
          services.state-listener.enable = enable;
        }
      ];
    };
  unitPath = "systemd/user/state-listener.service";
  unit = (hm pkgs true).config.xdg.configFile.${unitPath}.source;
  expected = [
    "Type=exec"
    "ExecStart=${state}/bin/state listener"
    "Restart=always"
    "RestartSec=5"
    "WantedBy=default.target"
  ];
  darwin = builtins.tryEval (hm darwinPkgs true).activationPackage.drvPath;
in
assert lib.assertMsg (
  !((hm pkgs false).config.xdg.configFile ? ${unitPath})
) "state-listener-module: a config without enable defines the unit";
assert lib.assertMsg (
  !darwin.success
) "state-listener-module: enabling it on darwin passes the platform assertion";
pkgs.runCommand "state-listener-module" { } ''
  cat ${unit}
  ${lib.concatMapStrings (line: "grep -qxF ${lib.escapeShellArg line} ${unit}\n") expected}
  touch $out
''
