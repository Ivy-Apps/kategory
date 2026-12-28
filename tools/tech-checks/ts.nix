# The /qa runtime's TypeScript in apps/playwright: Biome, tsc and Vitest.
# `checks.qa` is its end-to-end layer.
{
  pkgs,
  # The repository checked, from its flake.nix (`./.`).
  root,
  # apps/playwright's `typescript`: its sources and locked dependencies.
  typescript,
}:
let
  inherit (pkgs) lib;
  tools = import ./tools.nix { inherit pkgs; };

  lintSource = lib.fileset.toSource {
    inherit root;
    fileset = lib.fileset.unions [
      (root + "/biome.json")
      typescript.fileset
    ];
  };

  # `command` runs in the sources with `node_modules` installed.
  withDependencies =
    name: tools: command:
    pkgs.stdenvNoCC.mkDerivation {
      inherit name;
      inherit (typescript) src pnpmDeps;
      nativeBuildInputs = typescript.nativeBuildInputs ++ tools;
      buildPhase = ''
        runHook preBuild
        ${command}
        runHook postBuild
      '';
      installPhase = ''
        touch "$out"
      '';
    };
in
{
  ts-lint =
    pkgs.runCommand "ts-lint"
      {
        nativeBuildInputs = [ tools.biome ];
      }
      ''
        cd ${lintSource}
        biome ci --error-on-warnings --colors=off apps/playwright
        touch "$out"
      '';

  ts-types = withDependencies "ts-types" [ typescript.tsc ] "tsgo --noEmit -p .";

  ts-test = withDependencies "ts-test" [ ] "node_modules/.bin/vitest run";
}
