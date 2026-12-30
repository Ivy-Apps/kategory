# Renders the agent-agnostic subagent records, and the session's lead, as the
# agent files agy reads from a plugin's agents/. Everything agy-specific about a
# role is here. Its twin, whose `preload` this one copies:
# backends/opencode/codegen/role.nix.
#
# agy ignores a field it does not know, and a path that leads nowhere, without a
# word: check.nix looks at both. Not written:
#   tier, effort - a role runs on its lead's model. agy's own model tiers mean
#                  other models for each kind of login.
#   cache        - Claude's prompt cache lifetime; agy has no such setting.
#   operations   - only `spawn:`, as `agents:` (rosters.nix). The rest is prose,
#                  as in Claude Code.
{
  pkgs,
  lib,
  agents,
  # Who may start whom: rosters.nix.
  rosters,
  # skill.nix's: name -> { frontmatter; body; }.
  readSkill,
  # The file every agent opens with: glossary.nix.
  glossary,
  # The skills plugin's folder, an absolute path.
  skillsPlugin,
  # The folder of the agents' hooks, as seen from an agent file's.
  hooksDir,
  # Whether an agent gets the project's own CLAUDE.md and AGENTS.md.
  projectRules,
}:

let
  tools = import ./tools.nix;

  # The roles' files, by name, each given `instructions`' forAll and forRole on
  # top of its own.
  roles =
    instructions:
    lib.mapAttrs (
      name: role:
      agentFile {
        inherit name;
        hooksOf = name;
        inherit (role) description capabilities;
        # A role that leads a flow can also be the session's own agent.
        mainAgent = lib.elem name (lib.attrValues agents.leads);
        subagent = true;
        roster = rosters.${name}.agents;
        texts = agents.roleStart {
          texts = agents.renderRole instructions;
          inherit preload;
        } role;
      }
    ) agents.roles;

  # The session's own agent: every tool, every role, and no agent may start it.
  lead =
    name: instructions:
    agentFile {
      inherit name;
      hooksOf = "lead";
      description = "The lead of a session: it plans, delegates and answers the user.";
      capabilities = lib.attrNames tools;
      mainAgent = true;
      subagent = false;
      roster = rosters.lead.agents;
      texts = agents.renderLead instructions;
    };

  # An agent as { fields = its frontmatter; source = its file; }.
  agentFile =
    {
      name,
      # Whose folder of `hooksDir` it takes.
      hooksOf,
      description,
      capabilities,
      mainAgent,
      subagent,
      roster,
      texts,
    }:
    let
      fields = {
        inherit
          name
          description
          mainAgent
          subagent
          ;
        # One tool named twice ends the run.
        tools = lib.unique (lib.concatMap toolsOf capabilities);
        agents = map (role: "./${role}.md") roster;
        plugins = lib.optional (lib.elem "skill" capabilities) skillsPlugin;
        hooks = [ "${hooksDir}/${hooksOf}/hooks.json" ];
        # `//` is the project's root. One the project lacks is skipped.
        rules = lib.optionals projectRules [
          "//CLAUDE.md"
          "//AGENTS.md"
        ];
        # Else a project's own hooks, rules and MCP servers join.
        inheritCustomizations = false;
        inheritMcp = false;
      };
    in
    {
      inherit fields;
      # JSON is YAML, so no value needs quoting of its own.
      source = pkgs.concatText "${name}.md" (
        [
          (pkgs.writeText "${name}-header" ''
            ---
            ${lib.concatStringsSep "\n" (
              lib.mapAttrsToList (field: value: "${field}: ${builtins.toJSON value}") fields
            )}
            ---

          '')
          glossary
          (builtins.toFile "part-break" "\n")
        ]
        ++ texts
      );
    };

  # A role that may edit may also write.
  toolsOf = capability: tools.${capability} ++ lib.optionals (capability == "edit") tools.write;

  # Claude Code injects a role's `skills:` into its context at start. agy cuts
  # the skills it preloads, so the skill's body follows the role's instructions.
  # Its `${CLAUDE_SKILL_DIR}` becomes the frontend's spelling of that skill's
  # folder, which tools/relocate then points at the config folder.
  preload =
    skill:
    pkgs.writeText "${skill}-preload.md" (
      builtins.replaceStrings [ "\${CLAUDE_SKILL_DIR}" ] [ "~/.claude/skills/${skill}" ]
        (readSkill skill).body
    );
in
{
  inherit roles lead;
}
