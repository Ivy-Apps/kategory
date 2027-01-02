# agent-hook-antigravity: what each hook line runs for a profile's hooks. It
# translates agy's payload to the neutral contract and back, around the
# frontend's dispatcher, imported in process. See agy_hook.py.
#
# It needs no agy, so python-tests builds it on every system. Its twin:
# backends/opencode/hooks/adapter.nix.
{
  pkgs,
  # agent_hook.py as a Python library, from frontend.
  agentHook,
  # rule_match.py as a Python library, from frontend/ctx.
  ruleMatch,
  # codegen/tools.nix: agy's tools by their vendor-free name.
  tools,
}:

let
  # The program's own modules, compiled as frontend/hooks/default.nix compiles
  # agent_hook: a hook pays for it on every call.
  modules = pkgs.python3Packages.toPythonModule (
    pkgs.runCommand "agy-hook-modules" { } ''
      site=$out/${pkgs.python3.sitePackages}
      install -Dm644 ${./agy_project.py} $site/agy_project.py
      install -Dm644 ${./agy_protocol.py} $site/agy_protocol.py
      install -Dm644 ${./agy_store.py} $site/agy_store.py
      install -Dm644 ${./agy_transcript.py} $site/agy_transcript.py
      ${pkgs.python3.interpreter} -m compileall -q --invalidation-mode unchecked-hash $site
    ''
  );
in
{
  # The guards import them too.
  inherit modules;

  toolsFile = pkgs.writeText "antigravity-tools.json" (builtins.toJSON tools);

  # flake8 off: `python-lint` and `python-types` are the Python gate.
  bin = pkgs.writers.writePython3Bin "agent-hook-antigravity" {
    doCheck = false;
    libraries = [
      agentHook
      ruleMatch
      modules
    ];
  } (builtins.readFile ./agy_hook.py);
}
