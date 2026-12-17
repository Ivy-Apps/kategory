# OpenCode 2.5.1's tools by their vendor-free name (programs/agents/hooks'
# vocabulary.json, every name but `other`): the one table a role's
# `permission`, the AGENTS.md glossary and the hook adapter read.
#
#   tools      - the tool ids a hook sees
#   permission - the permission actions a role with that capability is
#                allowed. write, edit and patch share `edit`. glob and grep
#                search what `read` reads, so a role that may read may search.
#   spawner    - delegate's alone: the plugin's tool that starts the
#                kernel's ready list (plugin/kategory.js). One name for its
#                key, its permission and the STATE_SPAWNER the kernel reads.
#                Not among `tools`: its own call spawns nothing a hook should
#                see; its children's subagent envelopes do.
#
# null: OpenCode has no such tool. A subagent's last reply is its hand-back,
# and no agent can stop another. Its `subagent` call with a `sessionID` does
# continue an agent, but its hooks there are unprobed: with no continueAgent
# tool, STATE_CONTINUER stays unset and the kernel spawns a fresh successor.
let
  spawner = "spawn_agents";
in
{
  shell = {
    tools = [ "shell" ];
    permission = [ "shell" ];
  };
  read = {
    tools = [ "read" ];
    permission = [
      "read"
      "glob"
      "grep"
    ];
  };
  # patch replaces edit and write on gpt- models.
  edit = {
    tools = [
      "edit"
      "patch"
    ];
    permission = [ "edit" ];
  };
  write = {
    tools = [ "write" ];
    permission = [ "edit" ];
  };
  web = {
    tools = [
      "webfetch"
      "websearch"
    ];
    permission = [
      "webfetch"
      "websearch"
    ];
  };
  delegate = {
    tools = [ "subagent" ];
    permission = [
      "subagent"
      spawner
    ];
    inherit spawner;
  };
  skill = {
    tools = [ "skill" ];
    permission = [ "skill" ];
  };
  handback = null;
  stopAgent = null;
  continueAgent = null;
}
