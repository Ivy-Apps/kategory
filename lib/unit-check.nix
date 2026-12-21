# `module` in a real Home Manager configuration: with
# `services.<service>.enable` the generated unit `<service>.service` holds
# each `expected` line exactly, a config without `enable` gets no unit, and
# enabling it on darwin fails its platform assertion. It proves the unit
# file, not a running unit: the sandbox has no systemd user session.
{
  pkgs,
  darwinPkgs,
  homeManagerConfiguration,
  module,
  service,
  expected,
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
          services.${service}.enable = enable;
        }
      ];
    };
  unitPath = "systemd/user/${service}.service";
  unit = (hm pkgs true).config.xdg.configFile.${unitPath}.source;
  darwin = builtins.tryEval (hm darwinPkgs true).activationPackage.drvPath;
in
assert lib.assertMsg (
  !((hm pkgs false).config.xdg.configFile ? ${unitPath})
) "${service}-module: a config without enable defines the unit";
assert lib.assertMsg (
  !darwin.success
) "${service}-module: enabling it on darwin passes the platform assertion";
pkgs.runCommand "${service}-module" { } ''
  cat ${unit}
  ${lib.concatMapStrings (line: "grep -qxF ${lib.escapeShellArg line} ${unit}\n") expected}
  touch $out
''
