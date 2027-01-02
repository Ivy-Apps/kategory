# One Antigravity flavor, `name`: the profiles it folds in agy's format, as one
# read-only config folder in the store, and the launcher that starts agy with it.
# Only the launcher forces `agy`, so the rest also builds on a system it has no
# package for. Its twin, which `placements`,
# the build and the manifest follow: backends/opencode/flavor.nix.
#
# `projectRules`: whether its agents get the project's own CLAUDE.md and
# AGENTS.md. `interactive`: whether a person is at the terminal, see
# launch/default.nix.
#
#   config/          agy's own config, which lists the two plugins
#   kit/             the skills plugin
#   kit/roles/       the agents plugin. A second one, as an agent may start any
#                    agent of a plugin it names, and roles name the skills'. In
#                    `kit`, so one relocate run sees every text
#   settings.json    with @HOME@ for the launcher to fill in
#   rosters.json     who may start whom
#   hooks/, env.sh   what runs for each agy event: hooks/default.nix. The part
#                    for a typed prompt is in `kit`
#
# agy puts a plugin's name before its skills' when a folder of the path is called
# `plugins`, so none is.
{
  pkgs,
  lib,
  agy,
  agents,
  # What secret-paths.nix gives.
  secretPaths,
  # The program that wakes a lead: relay/wake.nix.
  wake,
}:

let
  skill = import ./codegen/skill.nix { inherit pkgs lib agents; };
  rosters = (import ./codegen/rosters.nix { inherit lib; }).rosters agents.roles;
  glossary = import ./codegen/glossary.nix { inherit pkgs lib; };
  glossaryText = agents.holds.text {
    source = ./codegen/glossary.nix;
    file = glossary;
  };

  mkFlavor =
    {
      name,
      profiles,
      projectRules ? true,
      interactive ? true,
    }:
    let
      profile = agents.fold profiles;
      inherit (profile) instructions;
      # chief needs what agy does not offer it yet.
      skills = lib.remove "chief" profile.skills;
      inherit (import ./settings.nix { inherit lib secretPaths; }) settings launchEnv;

      agentsDir = "kit/roles/agents";
      role = import ./codegen/role.nix {
        inherit
          pkgs
          lib
          agents
          rosters
          glossary
          projectRules
          ;
        readSkill = skill.read;
        # agy also takes a relative path, but then never runs the plugin's hook.
        skillsPlugin = "@out@/kit";
        hooksDir = "../../../hooks";
      };
      # A role that leads a flow can be started as the session's own agent, but
      # its file lacks the rest of the lead's text (OpenCode's `roleLeadFiles`):
      # its subagents, which read the same file, would get that text too.
      roleFiles = role.roles instructions;
      leadFile = role.lead leadName instructions;
      contents = agents.holds.contents instructions;

      # A project's agent wins over ours of the same name. So the lead's name
      # follows from the build: from all it goes with, and its own file under a
      # fixed name.
      leadName = "kategory-lead-${builtins.substring 0 8 (builtins.hashString "sha256" buildId)}";
      buildId = builtins.unsafeDiscardStringContext (
        builtins.toJSON {
          beside = map ({ path, source, ... }: [
            path
            "${source}"
          ]) besideLead;
          lead = "${(role.lead "lead" instructions).source}";
        }
      );

      hooks = import ./hooks {
        inherit
          pkgs
          lib
          agents
          secretPaths
          projectRules
          wake
          ;
        inherit (profile) hooks;
        rostersFile = ownFiles."rosters.json";
      };

      # The config folder's files: each its path in the folder, its source and
      # what it holds. The build and the manifest both read this list.
      placements = besideLead ++ [
        {
          path = "${agentsDir}/lead.md";
          inherit (leadFile) source;
          holds = contents.lead;
        }
      ];
      besideLead =
        map (
          skillName:
          let
            placed = skill.placement skillName;
          in
          placed // { path = "kit/${placed.path}"; }
        ) skills
        ++ lib.mapAttrsToList (roleName: file: {
          path = "${agentsDir}/${roleName}.md";
          inherit (file) source;
          holds = contents.roles.${roleName};
        }) roleFiles
        ++ lib.mapAttrsToList (path: source: {
          inherit path source;
          holds = agents.holds.noText;
        }) ownFiles;

      # agy's config, which holds no agent text.
      ownFiles =
        lib.mapAttrs (path: json "${name}-${baseNameOf path}") {
          # Agent Plugins 1.1.0.
          "kit/plugin.json" = {
            "$schema" = "https://agent-plugins.org/schemas/1.1.0/plugin.schema.json";
            name = "kategory";
            description = "The harness's skills.";
            inherit version;
          };
          # Google's own format, which has no `$schema`: Agent Plugins has no
          # agents.
          "kit/roles/plugin.json" = {
            name = "kategory-roles";
            description = "The harness's agents.";
            inherit version;
          };
          "settings.json" = settings;
          "rosters.json" = rosters;
          # agy takes absolute paths only, so the build fills in @out@.
          "config/plugins.json".entries = map (plugin: { path = "@out@/${plugin}"; }) plugins;
          # agy's own plugin that starts agents, beside our roles.
          "config/config.json".plugins.swarm.enabled = false;
          # agy writes each of these where it is missing, and this folder is
          # read-only.
          "config/mcp_config.json".mcpServers = { };
          "config/projects/default-cli-project.json" = { };
        }
        // {
          "config/.migrated" = pkgs.emptyFile;
        }
        // hooks.files;
      # Nix pins the plugins. `--strict` wants a version.
      version = "0.0.1";
      json = fileName: value: pkgs.writeText fileName (builtins.toJSON value);

      # The plugins' folders.
      plugins = [
        "kit"
        "kit/roles"
      ];

      # Folded so one path with two sources is an eval error.
      links = pkgs.linkFarm "${name}-links" (
        agents.foldTargets (map ({ path, source, ... }: { ${path} = source; }) placements)
      );

      # relocate runs on the agents' texts alone: the deny rules name ~/.claude
      # paths that must stay.
      configDir = pkgs.runCommand "${name}-config" { } ''
        cp -rL ${links} "$out"
        chmod -R u+w "$out"
        rm -r "$out/kit"
        bash ${import ../../tools/relocate} ${links}/kit "$out/kit" ${lib.escapeShellArg agents.homePathPattern}
        substituteInPlace "$out"/config/plugins.json "$out"/hooks/config.json \
          "$out"/hooks/*/hooks.json "$out"/kit/hook "$out"/${agentsDir}/*.md --subst-var out
      '';

      # config folder -> the program that starts agy with it.
      launcherFor =
        import ./launch
          {
            inherit pkgs lib agy;
            agentHook = agents.hooks.module;
            hookModules = hooks.modules;
          }
          {
            inherit
              name
              leadName
              launchEnv
              interactive
              ;
            inherit (profile) runtime;
            inherit (hooks.timing) firstAnswer;
          };

      # Every agent's frontmatter, by file name.
      agentFields = lib.mapAttrs (_: file: file.fields) (roleFiles // { lead = leadFile; });

      refused = refusals name profile;
    in
    assert lib.assertMsg (refused == [ ]) (lib.concatStringsSep "\n" refused);
    {
      inherit
        placements
        configDir
        leadName
        launchEnv
        settings
        agentFields
        launcherFor
        ;
      launcher = launcherFor configDir;
      inherit (hooks) hookAdapter timing promptTiming;
      hookModules = hooks.modules;

      # For check.nix: every file another one names, by its path in the folder.
      targets = lib.unique (
        map (plugin: "${plugin}/plugin.json") plugins
        ++ lib.concatMap (
          fields:
          map (agent: "${agentsDir}/${agent}") fields.agents
          ++ map (plugin: "${lib.removePrefix "@out@/" plugin}/plugin.json") fields.plugins
          ++ map (file: "${agentsDir}/${file}") fields.hooks
        ) (lib.attrValues agentFields)
      );

      # This flavor's entry in `agents.manifest`.
      manifest = {
        inherit configDir;
        # A role's file holds the skills it preloads: see codegen/role.nix.
        preloads = "file";
        everyAgent = [ glossaryText ];
        rows = map (
          { path, holds, ... }:
          {
            file = "${configDir}/${path}";
            inherit holds;
          }
        ) placements;
      };
    };

  # What a folded profile asks for that this backend has no wiring for, one
  # message each. A backend that dropped it in silence would lie.
  refusals =
    name:
    { secretFiles, mcp, ... }:
    lib.optional (
      secretFiles != { }
    ) "${name}: secret files have no Antigravity wiring: ${toString (lib.attrNames secretFiles)}"
    ++ lib.optional (
      mcp != { }
    ) "${name}: MCP servers have no Antigravity wiring: ${toString (lib.attrNames mcp)}";
in
{
  inherit mkFlavor refusals;
}
