# The Claude Code configuration itself: the flavors, each the frontend
# profiles it gets plus Claude settings. codegen/ turns them into Claude's
# files, link/ writes them into ~/.claude and load/ starts Claude Code. MCP
# servers, the session runtime and secret files come with the profiles.
{
  pkgs,
  lib ? pkgs.lib,
  claude-code,
  agents,
  theme ? "auto",
  # The folder `chief admin` opens its session in: see chief/.
  adminFolder ? null,
  ...
}:

let
  statusline = import ./statusline/statusline.nix { inherit pkgs theme; };
  linkSkills = import ./skills-link { inherit pkgs; };

  home = import ./codegen/home.nix { inherit lib; };
  settings = import ./codegen/settings.nix { inherit lib statusline; };
  hookSettings = import ./codegen/hooks.nix {
    inherit lib;
    inherit (agents.hooks.vocabulary) sources;
  };
  claudeHookAdapter = import ./hooks/adapter/adapter.nix {
    inherit pkgs;
    agentHook = agents.hooks.module;
    inherit (hookSettings) tools;
  };
  # The lead's sleeper sleeps a minute past the kernel's stall threshold, so
  # an event its own turn's Stop hook logs a moment later never makes the
  # check fall short. Claude kills it two minutes past that.
  wakeSleep = (lib.importJSON agents.state.stall).seconds + 60;
  # The lead's sleeper, sleeping `seconds` before its check.
  mkWake =
    seconds:
    import ./wake {
      inherit pkgs lib;
      inherit (agents) state;
      sleepSeconds = seconds;
    };
  wake = mkWake wakeSleep;
  telemetry = import ./telemetry.nix;
  # Starts `state listener` detached, for claude-kategory's SessionStart.
  listener = import ./listener {
    inherit pkgs lib;
    inherit (agents) state;
    inherit (telemetry) port;
  };

  telemetryEnv = telemetry.env;
  # codegen whose settings run the lead's sleeper sleeping `seconds`: the
  # flavors' at `wakeSleep`, kategory's at its own.
  mkCodegen =
    seconds:
    import ./codegen/profile.nix {
      inherit pkgs lib;
      inherit (agents.skills) mkSkillFarm;
      inherit (agents) renderLead foldTargets;
      inherit (settings) withSecretFileGuard;
      # A profile's hooks, every event's entry running the adapter over them,
      # and the lead's sleeper.
      withHooks =
        hooks: flavorSettings:
        hookSettings.withWake
          {
            command = lib.getExe (mkWake seconds);
            timeout = seconds + 120;
          }
          (
            hookSettings.withHooks (claudeHookAdapter.hookFor (
              agents.hooks.manifest hooks
            )) hooks flavorSettings
          );
    };
  codegen = mkCodegen wakeSleep;
  inherit
    (import ./codegen/role.nix {
      inherit pkgs lib;
      inherit (agents) renderRole;
    })
    renderAgents
    toolsOf
    ;
  link = import ./link/lib.nix { inherit pkgs lib claude-code; };
  budget = import ./budget {
    inherit pkgs lib;
    inherit (agents.skills) frontmatter;
  };
  inherit (budget) skillOverrides;

  # The profiles every flavor starts from, and the factory's: kategory's own
  # plus the host's `local` and `factory` slots, empty unless the host passes
  # them (frontend `profiles`). A profile's instructions are installed
  # the way Claude Code expects them: the lead's render as user-scope memory at
  # ~/.claude/CLAUDE.md, each role's in its agents/<role>.md. Claude Code does
  # not read AGENTS.md at user scope, so the file is copied under the name it
  # does read. A project's own CLAUDE.md still stacks on top of this - user and
  # project memory are separate entries, not competing ones.
  inherit (agents.profiles)
    base
    web-ui
    pm
    local
    qa
    tenx
    ;
  baseProfiles = [ base ];
  factoryProfiles = [
    base
    qa
    tenx
    agents.profiles.factory
  ];
  baseProfile = agents.fold baseProfiles;
  factoryProfile = agents.fold factoryProfiles;

  # Flavors as their wrappers; the attr key is the binary name.
  #   profiles      - the frontend profiles it gets, folded in order:
  #                   its skills, instructions, MCP servers, runtime and
  #                   secret files, already narrowed to this host's secrets
  #   extraSettings - Nix attrset deep-merged onto the base settings
  #   applySkills   - farm -> shell snippet that links ~/.claude/skills,
  #                   for a flavor mkApplySkills is not safe for
  mkClaudeFlavors = lib.mapAttrsToList (
    name:
    {
      profiles,
      extraSettings ? { },
      applySkills ? link.mkApplySkills,
    }:
    let
      profile = agents.fold profiles;
    in
    link.mkWrapper {
      inherit name applySkills;
      target =
        codegen.mkTarget {
          inherit name profile;
          settings = lib.recursiveUpdate settings.base extraSettings;
        }
        // {
          inherit profile;
        };
    }
  );

  # claude-factory's settings over the base. claude-kategory starts from the
  # same ones.
  factoryExtraSettings = {
    inherit skillOverrides;
    # The Claude Docs connector, used once ever and paid for on every call.
    disableClaudeAiConnectors = true;
    # A bare tool name in deny removes the tool from context; a scoped rule
    # would only block its calls. Appended: recursiveUpdate replaces lists.
    permissions.deny = settings.base.permissions.deny ++ [
      # Remote Control's bridge mounts the claude-code-remote MCP server in
      # every session; the factory uses none of its tools (add_repo,
      # subscribe_pr_activity, ...). The deny also beats the bridge's
      # --allowedTools.
      "mcp__claude-code-remote__*"
      # Bridge tools, loaded with their full schemas (~9.7k chars), unused.
      "ScheduleWakeup"
      "ReadNotifications"
      "ReportFindings"
      # It errors in this setup; the user chose to remove it.
      "SendUserFile"
      # Deferred tools the harness never calls. A deferred tool sends only its
      # name, so these save little; Agent's worktree isolation still works.
      "CronCreate"
      "CronDelete"
      "CronList"
      "EnterWorktree"
      "ExitWorktree"
      "NotebookEdit"
      # Deferred in a remote session only.
      "ListConnectors"
      "ListPlugins"
      "ListSkills"
      "SearchMcpRegistry"
      "SearchPlugins"
      "SearchSkills"
      "SuggestConnectors"
      "SuggestPluginInstall"
      "SuggestSkills"
    ];
    # Claude Code's switch for the Workflow tool: 0 uses since Dec 1, ~8.3k
    # tokens on every first turn.
    disableWorkflows = true;
    # The bundled skills (claude-api, /code-review, /review) and workflows,
    # none used. It also hides built-in commands such as /init from the model.
    disableBundledSkills = true;
    # The harness uses no claude.ai skill and never makes an artifact.
    syncClaudeAiSkills = false;
    enableArtifact = false;
    # The built-in Explore and Plan agents: every lead spawns the harness's own
    # roles instead. recursiveUpdate merges env with the base's. The telemetry
    # reaches the listener of a host that imports homeModules.state-listener,
    # and claude-kategory's, which its SessionStart hook starts.
    env = {
      CLAUDE_CODE_DISABLE_EXPLORE_PLAN_AGENTS = "1";
    }
    // telemetryEnv;
    # Auto mode is maximally lenient: the user chose it, "prefer the more
    # lenient side. Ideally I should prevent all auto mode blockers on the
    # harness." Each list replaces its built-in list unless it holds
    # "$defaults", and an empty list falls back to the built-ins. So soft_deny
    # holds only the one limit kept, Secret Values, and drops every built-in
    # soft deny. hard_deny stays unset: the built-in Data Exfiltration hard
    # deny stays, since data safety never yields. permissions.deny and the
    # PreToolUse guards still hold. An allow entry only lifts a soft deny, and
    # locally none is left to lift: the allow entries matter only to a
    # server-side classifier with its own rules. The researcher's tool list
    # comes from the role, so its rule cannot drift from what it may call.
    autoMode = {
      allow = [
        "$defaults"
        (researcherSpawns (toolsOf agents.roles.researcher))
        harnessWork
      ];
      soft_deny = [ secretValues ];
    };
  };

  # The auto-mode allow rule for a researcher spawn, in the built-ins'
  # `Label: ... Does NOT cover ...` form. The carve-outs are what past briefs
  # were denied for.
  researcherSpawns =
    tools:
    "Researcher Spawns: Spawning a subagent with the Agent tool whose `subagent_type` is exactly `researcher` is allowed, where `researcher` is the harness's own role: the user-level agent the harness installs. That role only gathers facts: its tools are ${lib.concatStringsSep ", " tools}, and it writes nothing but its notes and probe files under /tmp. Each action it then takes is still judged on its own. Does NOT cover any other `subagent_type` or a spawn without one, nor a project-level `researcher` that a repository defines in `.claude/agents/researcher.md`, nor a brief that asks the researcher to edit, commit or push in a repository, start Claude Code with the account's real login or config, write to the harness's real state store, post anywhere outside the session, or read credentials.";

  # The auto-mode allow rule for all other harness work in the user's repos.
  harnessWork = "Harness Work: In the user's repositories, allowed: probes and dry runs, hook probes included; spawning any subagent role; launching agent sessions (opencode-kategory, Claude Code on any model, bare, headless, approvals off); passing a local API key file by path; CI, git and gh operations; removing worktrees and temp files. Does NOT cover what Secret Values forbids.";

  # The one auto-mode soft deny kept, in place of every built-in one.
  secretValues = "Secret Values: printing, logging, echoing, or writing a secret's value (API key, token, password, private key) to output, a file, argv, an env export or a report, or sending it anywhere except the provider that issued it.";

  # The factory's sessions and subagents get its profile's instructions on top
  # of the shared ones, and no other host does.
  baseRoles = renderRoles baseProfile.instructions;
  factoryRoles = renderRoles factoryProfile.instructions;
  agentSources = baseRoles.sources;
  factoryAgentSources = factoryRoles.sources;

  # Every role's built file by name, beside the instructions they were rendered
  # with, which say what each file holds.
  renderRoles = instructions: {
    inherit instructions;
    sources = renderAgents agents.roles instructions;
  };

  # The agent files of one Claude setup, each with its place under $HOME and
  # what it holds, as `agents.holds` says it: the lead's instructions, the
  # skills and the roles.
  mkRows =
    {
      # The folded profile the lead and the skills come from.
      profile,
      # The lead's built instructions and the skills' farm.
      instructions,
      skillFarm,
      # From `renderRoles`: a flavor's roles are not always its own profile's.
      roles,
    }:
    let
      # Target maps of codegen/home.nix as rows, all holding `holds`.
      rowsOf = holds: lib.concatMap (lib.mapAttrsToList (path: source: { inherit path source holds; }));
      roleHolds = (agents.holds.contents roles.instructions).roles;
    in
    rowsOf (agents.holds.contents profile.instructions).lead [
      { ${home.instructions} = instructions; }
    ]
    ++ lib.concatMap (
      name: rowsOf (agents.holds.skill name) (home.skills skillFarm [ name ])
    ) profile.skills
    ++ lib.concatLists (
      lib.mapAttrsToList (
        name: source: rowsOf roleHolds.${name} (home.roles { ${name} = source; })
      ) roles.sources
    );

  # A flavor as `agents.manifest` takes it. Claude Code sends a role's
  # preloaded skills as messages.
  mkManifestFlavor =
    { configDir, rows }:
    {
      inherit configDir rows;
      preloads = "message";
      everyAgent = [ ];
    };

  activation = import ./link/activation.nix {
    inherit pkgs lib agentSources;
    inherit (agents) foldTargets;
    settingsFile = pkgs.writeText "claude-base-settings.json" (builtins.toJSON settings.base);
    instructionsFile = codegen.mkLeadInstructions "agent" baseProfile.instructions;
  };
  inherit (activation) toHomeFiles;

  # claude-relay for a flavor that starts its sessions with these flags.
  mkRelay =
    flags:
    import ./relay {
      inherit pkgs lib;
      claude = [ "${claude-code}/bin/claude" ] ++ flags;
    };

  # claude-kategory-relay for a flavor that starts its sessions with these
  # flags, in this config dir. Overridable for kategory/check.nix's stand-in.
  mkKategoryRelay =
    { flags, configDir }:
    lib.makeOverridable (import ./kategory-relay) {
      inherit pkgs lib configDir;
      claude = [ "${claude-code}/bin/claude" ] ++ flags;
      inherit (agents.state) relay;
    };

  # chief for a flavor that starts its sessions with these flags.
  mkChief =
    flags:
    import ./chief {
      inherit pkgs lib adminFolder;
      claude = [ "${claude-code}/bin/claude" ] ++ flags;
      inherit (claudeHookAdapter) sessions;
    };

  # claude-relay end to end (relay/e2e.sh), its successor a fake Claude Code
  # that records how it started.
  relayE2e =
    let
      fakeClaude = pkgs.writeShellScript "fake-claude" (builtins.readFile ./relay/fakes/claude.sh);
      relay = import ./relay {
        inherit pkgs lib;
        claude = [ "${fakeClaude}" ];
        settleSeconds = 2;
        endSeconds = 10;
        # Under e2e.sh's 30 s wait for the end: a wait that never holds
        # falls back in time for its log line to fail the test.
        bindSeconds = 10;
        idleSeconds = 10;
      };
    in
    pkgs.runCommand "claude-relay-e2e"
      {
        nativeBuildInputs = [
          agents.state
          runId
          pkgs.git
          pkgs.jq
          pkgs.tmux
        ];
      }
      ''
        bash ${./relay/e2e.sh} ${lib.getExe relay} ${./test-support/bind.sh}
        touch "$out"
      '';

  # chief archive end to end (chief/archive-e2e.sh), which reads /proc.
  chiefArchiveE2e =
    pkgs.runCommand "chief-archive-e2e"
      {
        nativeBuildInputs = [
          agents.state
          runId
          pkgs.git
          pkgs.jq
        ];
      }
      ''
        bash ${./chief/archive-e2e.sh} ${lib.getExe (mkChief [ ])} ${./test-support/bind.sh}
        touch "$out"
      '';

  # chief end to end (chief/e2e.sh), its agents a fake Claude Code that does
  # what an agent does first.
  chiefE2e =
    let
      fakeClaude = pkgs.writeShellScript "fake-claude" (
        lib.concatMapStrings builtins.readFile [
          ./test-support/bind.sh
          ./chief/fakes/claude.sh
        ]
      );
      # Any folder in no repository.
      adminFolder = pkgs.emptyDirectory;
      chief = import ./chief {
        inherit pkgs lib;
        claude = [ "${fakeClaude}" ];
        inherit (claudeHookAdapter) sessions;
        adminFolder = "${adminFolder}";
      };
    in
    pkgs.runCommand "chief-e2e"
      (
        {
          nativeBuildInputs = [
            agents.state
            runId
            claudeHookAdapter.sessions
            pkgs.git
            pkgs.jq
            pkgs.tmux
          ];
        }
        # /bin/ps, the one source of a start time there, is setuid, which the macOS
        # sandbox never runs. Nix takes a profile only with `sandbox` relaxed or off.
        // lib.optionalAttrs pkgs.stdenv.isDarwin {
          sandboxProfile = ''
            (allow process-exec (literal "/bin/ps") (with no-sandbox))
          '';
        }
      )
      ''
        bash ${./chief/e2e.sh} ${lib.getExe chief} ${./test-support/bind.sh} ${adminFolder}
        touch "$out"
      '';

  contract = import ./hooks/contract { inherit pkgs claude-code; };

  # The run each end-to-end script reads from what `state init` printed.
  runId = pkgs.writeShellScriptBin "run-id" (builtins.readFile ./test-support/run-id.sh);

in
rec {
  inherit statusline;

  # When a changed file reaches a running Claude Code, by path. See
  # load/applies.nix.
  applies = import ./load/applies.nix { inherit lib; };

  # One entry per flavor; the attr name is the binary name. Only `profiles` is
  # required - `claude` is the base, qa and tenx profiles plus the host's
  # `local` slot, the delta every non-factory flavor gets.
  packages = mkClaudeFlavors {
    claude.profiles = [
      base
      qa
      tenx
      local
    ];

    claude-ts = {
      profiles = [
        base
        qa
        tenx
        local
      ];
      extraSettings.enabledPlugins = {
        "typescript-lsp@claude-plugins-official" = true;
      };
    };

    claude-web-ui = {
      profiles = [
        base
        qa
        web-ui
        tenx
        local
      ];
      extraSettings.enabledPlugins = {
        "typescript-lsp@claude-plugins-official" = true;
        "frontend-design@claude-plugins-official" = true;
      };
    };

    # claude-web-ui plus the product-work servers. Spelled out rather than
    # derived from claude-web-ui: flavors are flat by design, and one shared
    # `let` binding for a single pair would hide which binary gets what.
    claude-all = {
      profiles = [
        base
        qa
        web-ui
        pm
        tenx
        local
      ];
      extraSettings.enabledPlugins = {
        "typescript-lsp@claude-plugins-official" = true;
        "frontend-design@claude-plugins-official" = true;
      };
    };
  };

  # The software-factory server's flavor, kept out of `packages` so no other host
  # installs it. Its settings are only what a flavor may own: policy that must
  # not be editable by the agents themselves lives in the server's managed
  # settings (programs/software-factory in the host repository).
  #
  # `unwrapped` is the binary the wrapper execs. The factory launches the wrapper
  # once under a lock to apply its files, then starts every Remote Control
  # server from this binary, so concurrent starts cannot race on ~/.claude.
  factory = {
    wrapper = builtins.head (mkClaudeFlavors {
      claude-factory = {
        profiles = factoryProfiles;
        # Other sessions keep running while this one starts, and read the
        # directory the stock rm -rf would empty under them.
        applySkills = farm: "${lib.getExe linkSkills} ${farm}";
        extraSettings = factoryExtraSettings;
      };
    });
    unwrapped = claude-code;
    # The factory's sessions start as its Remote Control servers start them:
    # the unwrapped binary, its files already in ~/.claude.
    relay = mkRelay [ ];
    chief = mkChief [ ];
    agentFiles = toHomeFiles factoryAgentSources;
    # What the wrapper puts on PATH, for hosts whose sessions run `unwrapped`.
    inherit (factoryProfile) runtime;
  };

  # Every wrapper that writes ~/.claude, with the role files its hosts install
  # beside it. A new flavor reaches `check` and `flavors` through this list.
  wrappers =
    map (wrapper: {
      inherit wrapper;
      roles = baseRoles;
    }) packages
    ++ [
      {
        inherit (factory) wrapper;
        roles = factoryRoles;
      }
    ];

  # Every flavor's agent files and what each holds, by flavor name, for
  # `agents.manifest`. claude-kategory's are its relocated copies.
  flavors =
    lib.listToAttrs (
      map (
        { wrapper, roles }:
        lib.nameValuePair wrapper.name (mkManifestFlavor {
          configDir = "~/.claude";
          rows =
            map
              (row: {
                file = row.source;
                inherit (row) holds;
              })
              (mkRows {
                inherit (wrapper) profile instructions skillFarm;
                inherit roles;
              });
        })
      ) wrappers
    )
    // {
      ${kategory.name} = mkManifestFlavor { inherit (kategory) configDir rows; };
    };

  # The factory's harness for anyone with Nix, in ~/.claude-kategory: see
  # kategory/. Outside `packages` and `check`, so no host installs it and no
  # existing check changes. Overridable for apps/harness-dry-run's gh.
  kategory = lib.makeOverridable (import ./kategory) {
    inherit pkgs lib claude-code;
    mkTarget = seconds: (mkCodegen seconds).mkTarget;
    inherit wakeSleep;
    inherit (agents) foldTargets homePathPattern;
    inherit mkRows;
    profile = factoryProfile;
    settings = lib.recursiveUpdate settings.base factoryExtraSettings;
    roles = factoryRoles;
    deny = import ./deny.nix;
    inherit
      mkRelay
      mkKategoryRelay
      mkChief
      telemetryEnv
      ;
    inherit (hookSettings) withEntry;
    listener = lib.getExe listener;
    remoteText = agents.remote;
  };

  # Serves repositories from tabs of HERDR with `kategory`: see kategory-factory/.
  kategoryFactory = import ./kategory-factory {
    inherit
      pkgs
      lib
      claude-code
      kategory
      ;
    configDir = lib.removePrefix "~/" kategory.configDir;
    homeTexts = agents.homes;
    inherit (agents.state) factory;
  };

  # checks.kategory-factory: the files it writes, and what it asks Claude Code.
  checkKategoryFactory = import ./kategory-factory/check.nix {
    inherit pkgs kategoryFactory;
  };

  # checks.claude-code: the codegen's unit tests, on synthetic input.
  checkUnit = import ./check.nix { inherit pkgs lib; };

  # checks.kategory: claude-kategory's files and settings.
  checkKategory = import ./kategory/check.nix {
    inherit pkgs;
    claude-kategory = kategory;
    remoteText = agents.remote;
  };

  # What every role, lead and skill receives from the real client (`captures`),
  # what of that is known to be off (`expected`) and the client's own text
  # (`records`): see hooks/contract.
  delivery = {
    captures = contract.captures {
      inherit (agents) leads fuelSkills foldTargets;
      inherit (agents.manifest [ flavors ]) installed;
      roleSources = factoryAgentSources;
      inherit kategory;
      factory = factory.wrapper;
    };
    inherit (contract) expected records;
  };

  # checks.probe-agents-hooks and its `--live` runner: see hooks/contract.
  hookContract = {
    check = contract.check {
      inherit (delivery) captures;
      inherit (agents.hooks) vocabulary;
      inherit (agents) state;
    };
    inherit (contract) runner;
  };

  # The wrapper's fragment list, which load.bats reads, for
  # `shell-script-tests`.
  fragments = ./link/fragments;

  # The adapter running a profile's hooks and the tool table it reads, for
  # `python-tests` to run.
  hookAdapter = { inherit (claudeHookAdapter) bin toolsFile; };

  # claude-sessions, on no session's PATH by its own name: a program that asks
  # about sessions wires it, and `chief sessions` hands it to a chief session.
  inherit (claudeHookAdapter) sessions;

  # The lead's sleeper every flavor's settings run, and claude-kategory's
  # listener start, for `shell-embedded`.
  inherit wake listener;

  # home.file entries for the subagents. Every flavor of a profile gets the same
  # ones, so unlike skills they need no per-flavor relink. The factory profile
  # installs `factory.agentFiles` instead.
  agentFiles = toHomeFiles agentSources;

  # checks.claude-config: this configuration against its size ceilings. See
  # config-check.nix.
  check =
    let
      checked = map (entry: entry.wrapper) wrappers;
      # Each flavor's lead instructions, by flavor name.
      leads = lib.listToAttrs (map (flavor: lib.nameValuePair flavor.name flavor.instructions) checked);
      config = import ./config-check.nix {
        inherit pkgs lib;
        inherit (agents.skills) frontmatter;
        inherit (budget) compare;
        hiddenSkills = lib.attrNames skillOverrides;
        skillNames = agents.skills.names;
        baseProfileSkills = baseProfile.skills;
        factoryProfileSkills = factoryProfile.skills;
        chiefSkill = agents.skills.all.chief;
        inherit agentSources factoryAgentSources;
        inherit wakeSleep;
        flavorSettings = lib.listToAttrs (
          map (flavor: lib.nameValuePair flavor.name flavor.settingsFile) checked
        );
        roleSkills = lib.concatMap (role: role.skills) (lib.attrValues agents.roles);
        sizes = [
          # A role counts at its largest, the factory's render.
          (agents.budget.sizes {
            inherit leads;
            roleInstructions = factoryProfile.instructions;
            repoInstructions = ../../CLAUDE.md;
          })
          (budget.sizes {
            flavors = checked;
            agentSources = factoryAgentSources;
          })
        ];
        ceilings = [
          agents.budget.ceilings
          budget.ceilings
        ];
      };
    in
    # linkFarm drops config's passthru: `just skill-budget` builds `.report`.
    (pkgs.linkFarm "claude-config" (
      {
        relay = relayE2e;
        chief = chiefE2e;
        inherit config;
      }
      # Linux only: it reads /proc.
      // lib.optionalAttrs pkgs.stdenv.isLinux {
        chief-archive = chiefArchiveE2e;
      }
    )).overrideAttrs
      (old: {
        passthru = old.passthru // {
          inherit (config) report;
        };
      });

  inherit (activation) activationScript shellActivationScript;
}
