# agent-hook-claude: what Claude's settings run for a profile's hooks. It
# translates Claude's hook JSON to the neutral contract and back, around the
# frontend's dispatcher, imported in process: one Python start per event,
# however many hooks it has. See claude_adapter.py.
{
  pkgs,
  # agent_hook.py as a Python library, from programs/agents.
  agentHook,
  # codegen/tools.nix: Claude's tools by their vendor-free name.
  tools,
}:

let
  toolsFile = pkgs.writeText "claude-hook-tools.json" (builtins.toJSON tools);

  # flake8 off: `python-lint` and `python-types` are the Python gate.
  bin = pkgs.writers.writePython3Bin "agent-hook-claude" {
    doCheck = false;
    libraries = [ agentHook ];
  } (builtins.readFile ./claude_adapter.py);

  # claude_adapter.py as a Python library: claude-sessions reads transcripts
  # with its parser.
  module = pkgs.python3Packages.toPythonModule (
    pkgs.runCommand "claude-adapter" { } ''
      site=$out/${pkgs.python3.sitePackages}
      install -Dm644 ${./claude_adapter.py} $site/claude_adapter.py
      # Compiled and unchecked, as agent_hook is (programs/agents/hooks).
      ${pkgs.python3.interpreter} -m compileall -q --invalidation-mode unchecked-hash $site
    ''
  );

  # Which sessions run, wait and what they said last. See claude_sessions.py.
  sessions = pkgs.writers.writePython3Bin "claude-sessions" {
    doCheck = false;
    libraries = [
      agentHook
      module
    ];
  } (builtins.readFile ./claude_sessions.py);
in
{
  inherit bin toolsFile sessions;

  # The settings entry running the hooks of `manifest` (agents.hooks.manifest).
  hookFor = manifest: {
    type = "command";
    command = "${bin}/bin/agent-hook-claude ${toolsFile} ${manifest}";
  };
}
