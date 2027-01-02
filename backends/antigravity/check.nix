# The flake checks of this backend:
#
# - checkConfig, checks.antigravity-config: what evaluation knows of the
#   flavors, then each built folder (check-config.sh). It needs no agy, so it
#   covers what `agy plugin validate` says nothing about;
# - checkValidate, checks.antigravity-validate: agy itself on each folder
#   (check-agy.sh).
{
  pkgs,
  lib,
  agy,
  agents,
  flavors,
  mkFlavor,
  # secrets -> { mkFlavor; ... } of a host that has them.
  flavorFor,
  refusals,
  # What a check that runs agy needs in the macOS sandbox.
  loopback,
}:

let
  budget = import ./budget { inherit lib; };
  skill = import ./codegen/skill.nix { inherit pkgs lib agents; };
  rosters = import ./codegen/rosters.nix { inherit lib; };
  secretGuardPaths = import ./secret-guard-paths.nix { inherit lib; };
  tools = import ./codegen/tools.nix;

  # On every flavor, `holds name flavor` for the claim `says`.
  every =
    says: holds:
    lib.all (name: lib.assertMsg (holds name flavors.${name}) "${name}: ${says}") (
      lib.attrNames flavors
    );
  # The same on every agent file's frontmatter, the lead's too.
  everyAgent =
    says: holds:
    every says (
      flavorName: flavor:
      lib.all (
        agent:
        lib.assertMsg (holds flavorName flavor.agentFields.${agent}) "${flavorName}: ${agent} ${says}"
      ) (lib.attrNames flavor.agentFields)
    );
  # The paths a flavor's agents may not read.
  deniedPaths =
    flavor:
    map (rule: lib.removeSuffix ")" (lib.removePrefix "read_file(" rule)) (
      lib.filter (lib.hasPrefix "read_file(") flavor.settings.permissions.deny
    );
  # The patterns of the rules on a shell command.
  commandRules =
    flavor:
    map (rule: lib.removeSuffix ")" (lib.removePrefix "command(regex:" rule)) (
      lib.filter (lib.hasPrefix "command(regex:") flavor.settings.permissions.deny
    );
  # Whether a rule stops the shell command, given as its words. As agy does, it
  # matches word by word, each word whole, and looks at the first words only.
  deniesWords =
    flavor: command:
    lib.any (
      rule:
      let
        patterns = lib.splitString " " rule;
      in
      lib.length patterns <= lib.length command
      && lib.all lib.id (
        lib.zipListsWith (pattern: word: builtins.match pattern word != null) patterns command
      )
    ) (commandRules flavor);
  # The same for a command with a `$(...)`, which agy matches as one text.
  deniesText =
    flavor: command: lib.any (rule: builtins.match rule command != null) (commandRules flavor);
  # The same for a command with no quotes.
  deniesCommand = flavor: command: deniesWords flavor (lib.splitString " " command);
  # The same for a script a shell is handed.
  deniesScript =
    flavor: script:
    deniesWords flavor [
      "bash"
      "-c"
      script
    ];

  # agy drops a field it does not know without a word. `model` is one it knows
  # and is not here: a role runs on its lead's.
  fieldsWeWrite = [
    "agents"
    "description"
    "hooks"
    "inheritCustomizations"
    "inheritMcp"
    "mainAgent"
    "name"
    "plugins"
    "rules"
    "subagent"
    "tools"
  ];

  agentLaws =
    assert everyAgent "has other fields than agy reads" (
      _: fields: lib.attrNames fields == fieldsWeWrite
    );
    assert everyAgent "takes in a project's own hooks, rules or MCP servers" (
      _: fields: fields.inheritCustomizations == false && fields.inheritMcp == false
    );
    assert everyAgent "lists a tool twice, which ends the run" (_: fields: lib.allUnique fields.tools);
    assert everyAgent "has the wrong project rules" (
      flavorName: fields:
      fields.rules == lib.optionals (flavorName != "antigravity-kategory-review") [
        "//CLAUDE.md"
        "//AGENTS.md"
      ]
    );
    # Else checkValidate, which starts the lead, proves the names of fewer tools.
    assert every "the lead lacks a tool of tools.nix" (
      _: flavor:
      lib.subtractLists flavor.agentFields.lead.tools (lib.concatLists (lib.attrValues tools)) == [ ]
    );
    true;

  hookLaws =
    assert every "the hook limits do not add up to agy's timeout" (
      _: flavor:
      lib.all
        (
          {
            hookTimeout,
            limit,
            grace,
            margin,
            ...
          }:
          limit > 0 && limit + grace + margin == hookTimeout
        )
        [
          flavor.timing
          flavor.promptTiming
        ]
    );
    # agy's own cap on a hook of a plugin in the portable format.
    assert every "the prompt hook may take over 30 s" (
      _: flavor: flavor.promptTiming.hookTimeout <= 30
    );
    # Else a role's hooks answer for another one.
    assert every "an agent has not its own hooks" (
      _: flavor:
      lib.all (agent: flavor.agentFields.${agent}.hooks == [ "../../../hooks/${agent}/hooks.json" ]) (
        lib.attrNames flavor.agentFields
      )
    );
    # agy never runs a hook of a plugin that has a relative path.
    assert everyAgent "names a plugin by a relative path" (
      _: fields: lib.all (lib.hasPrefix "@out@/") fields.plugins
    );
    true;

  settingsLaws =
    # Literal, so a path lost from secret-paths.nix fails. Each flavor also
    # denies the other flavors' logins.
    assert every "a secret path is not denied" (
      _: flavor:
      lib.subtractLists (deniedPaths flavor) [
        "@HOME@/.ssh"
        "/run/secrets"
        "@HOME@/.claude/.credentials.json"
        "@HOME@/.claude-kategory/.credentials.json"
        "@HOME@/.claude.json"
        "@HOME@/.claude-kategory/.claude.json"
        "@HOME@/.local/share/opencode"
        "@HOME@/.opencode-kategory/data/opencode"
        "@HOME@/.opencode-kategory-headless/data/opencode"
        "@HOME@/.opencode-kategory-review/data/opencode"
        "@HOME@/.antigravity-kategory/state/antigravity-oauth-token"
        "@HOME@/.antigravity-kategory-headless/state/antigravity-oauth-token"
        "@HOME@/.antigravity-kategory-review/state/antigravity-oauth-token"
        "@HOME@/.antigravity-kategory-review/state/antigravity-oauth-token-unified"
        "@HOME@/.antigravity-kategory-review/state/antigravity-oauth-token-unified-session"
        "@HOME@/.antigravity-kategory-review/state/mcp_oauth_tokens.json"
        "@HOME@/.antigravity-kategory/xdg-state/kategory-antigravity/addresses"
        "@HOME@/.antigravity-kategory-headless/xdg-state/kategory-antigravity/addresses"
        "@HOME@/.antigravity-kategory-review/xdg-state/kategory-antigravity/addresses"
        "@HOME@/.gemini/antigravity-cli/antigravity-oauth-token"
      ] == [ ]
    );
    # agy ignores any other path without a word.
    assert every "a secret path is not absolute, or has a `~` or a glob" (
      _: flavor: lib.all (path: builtins.match "(@HOME@)?/[^*~]+" path != null) (deniedPaths flavor)
    );
    assert every "a push to main is not denied" (
      _: flavor:
      lib.all (deniesCommand flavor) [
        "git push origin main"
        "git push -f origin +main"
        "git push origin HEAD:refs/heads/main"
        "git push origin main:other"
        "git push origin main --force"
        "git push origin HEAD:main --force --no-verify"
        "git -C /a/repo push origin main"
        "git -c push.default=current push origin HEAD:main --force"
        "git --no-pager push origin main"
        "git -C /a/repo -c a.b=c push origin main"
        "git -C /a/repo --no-pager push origin main"
        "git -c a.b=c -c d.e=f push origin HEAD:main --force"
        "git -C /a/repo -c a.b=c -c d.e=f push origin main"
        "nix develop -c git push origin main"
        "nix develop .#x -c git -C /a/repo push origin HEAD:main --force"
        "nix develop --command git push origin main"
      ]
    );
    assert every "a push to main in a script is not denied" (
      _: flavor:
      lib.all (deniesScript flavor) [
        "git push origin main"
        "cd /a/repo && git -C . push -f origin HEAD:main; echo done"
        "true\ngit -c a.b=c --no-pager push origin +main"
        "git push origin \"main\""
        "git push origin 'HEAD:main' --force"
        "git -P push origin main"
        "git -P --no-pager -C /a/repo push origin main"
      ]
      && lib.all (shell: deniesWords flavor (shell ++ [ "git push origin main" ])) [
        [
          "sh"
          "-c"
        ]
        [
          "bash"
          "-lc"
        ]
        [
          "bash"
          "-euo"
          "pipefail"
          "-c"
        ]
        [
          "nix"
          "develop"
          "-c"
          "bash"
          "-c"
        ]
      ]
    );
    assert every "a push to main beside or in a substitution is not denied" (
      _: flavor:
      lib.all (deniesText flavor) [
        "out=$(git push origin main 2>&1)"
        "out=\"$(git -C /a/repo push origin HEAD:main)\"; echo \"$out\""
        "echo \"$(date)\" && git push origin main"
        "git push origin main && echo \"$(date)\""
      ]
    );
    assert every "a push to a branch like main is denied" (
      _: flavor:
      !lib.any (deniesCommand flavor) [
        "git push origin maintenance"
        "git push origin maintenance --force"
        "git push origin HEAD:maintenance --force --no-verify"
        "git -C /a/repo push origin maintenance"
        "git --no-pager push origin fix/main"
        "git -C /a/repo -c a.b=c push origin maintenance --force"
        "git -C /a/repo --no-pager log main"
        "git -C /a/repo log main"
        "git log main"
        "nix develop -c git push origin maintenance"
        "nix develop .#x -c git push origin feat"
        "nix develop -c git log main"
      ]
    );
    assert every "a script that pushes no main is denied" (
      _: flavor:
      !lib.any (deniesScript flavor) [
        "git push origin maintenance"
        "git push origin feat:fix/main"
        "git push origin feat && git log main -1"
        "git push origin feat\ngit log main -1"
        "git push -u origin feat; gh pr create --base main"
        "git log --grep \"push to main branch\""
        "git push origin \"maintenance\""
        "git -P push origin feat && git log main"
      ]
      && !lib.any (shell: deniesWords flavor (shell ++ [ "git push origin feat && git log main" ])) [
        [
          "bash"
          "-euo"
          "pipefail"
          "-c"
        ]
        [
          "nix"
          "develop"
          "-c"
          "bash"
          "-c"
        ]
      ]
    );
    assert every "a command with a substitution that pushes no main is denied" (
      _: flavor:
      !lib.any (deniesText flavor) [
        "out=$(git push origin feat 2>&1); git log main"
        "git push -u origin feat && gh pr create --body \"$(date)\" --base main"
        "git push origin \"$(git branch --show-current)\"\ngit log main"
        "git commit -m \"$(cat <<'EOF'\nRefuse a push to main (git push origin main)\nEOF\n)\""
      ]
    );
    assert every "agy may update itself" (
      _: flavor: flavor.launchEnv.AGY_CLI_DISABLE_AUTO_UPDATE == "1"
    );
    # Else the login is not in the file the secret paths name.
    assert every "agy may keep its login in a keyring" (
      _: flavor: flavor.launchEnv.AGY_CLI_FORCE_FILE_TOKEN_STORAGE == "1"
    );
    true;

  flavorLaws =
    assert every "the chief skill is in it" (
      _: flavor: !lib.any ({ path, ... }: path == "kit/skills/chief") flavor.placements
    );
    # Forced whole: a file that does not say what it holds throws.
    assert builtins.deepSeq (agents.manifest [
      (lib.mapAttrs (_: flavor: flavor.manifest) flavors)
    ]) true;
    # Only the lead's text differs between the two.
    assert lib.assertMsg (
      (mkFlavor {
        name = "antigravity-kategory";
        profiles = with agents.profiles; [
          base
          qa
          tenx
          local
          headless
        ];
      }).leadName != flavors.antigravity-kategory.leadName
    ) "leadName: another text of the lead keeps the lead's name";
    assert lib.assertMsg (
      refusals "x" {
        secretFiles.A_FILE = "a";
        mcp.a = { };
      } == [
        "x: secret files have no Antigravity wiring: A_FILE"
        "x: MCP servers have no Antigravity wiring: a"
      ]
    ) "refusals: a profile with secret files or MCP servers passes";
    assert lib.assertMsg (
      !(builtins.tryEval
        (mkFlavor {
          name = "antigravity-pm";
          profiles = [ agents.profiles.pm ];
        }).configDir.drvPath
      ).success
    ) "refusals: a flavor with the pm profile, which has MCP servers, builds";
    # The flavors above fold `qa` too, and build: they have no secret.
    assert lib.assertMsg (
      !(builtins.tryEval
        ((flavorFor { qa-sepolia-key = "/run/secrets/qa-sepolia-key"; }).mkFlavor {
          name = "antigravity-qa";
          profiles = [ agents.profiles.qa ];
        }).configDir.drvPath
      ).success
    ) "refusals: a flavor with the qa profile builds on a host that has its secret";
    true;

  # `script` once per flavor, with the arguments `argsOf` gives.
  onEachFlavor =
    script: argsOf:
    lib.concatMapStrings (flavor: ''
      bash ${script} ${lib.escapeShellArgs (argsOf flavor)}
    '') (lib.attrValues flavors);
in
{
  checkConfig =
    assert budget.check;
    assert skill.check;
    assert rosters.check agents.roles;
    assert every "the secret guard's paths" (_: flavor: secretGuardPaths.check (deniedPaths flavor));
    assert agentLaws;
    assert hookLaws;
    assert settingsLaws;
    assert flavorLaws;
    pkgs.runCommand "antigravity-config"
      {
        nativeBuildInputs = [ pkgs.jq ];
        env = {
          SKILL_BYTES = budget.limits.skillBodyBytes;
          PART_LINES = budget.limits.read.lines;
          PART_BYTES = budget.limits.read.bytes;
        };
      }
      ''
        ${onEachFlavor ./check-config.sh (flavor: [ flavor.configDir ] ++ flavor.targets)}
        touch "$out"
      '';

  checkValidate =
    pkgs.runCommand "antigravity-validate"
      (
        loopback
        // {
          nativeBuildInputs = [
            agy
            pkgs.jq
          ];
        }
      )
      ''
        ${onEachFlavor ./check-agy.sh (flavor: [
          flavor.configDir
          flavor.leadName
          (lib.count ({ path, ... }: lib.hasPrefix "kit/skills/" path) flavor.placements)
          (lib.length (lib.attrNames flavor.agentFields))
          "${./launch/settings.jq}"
        ])}
        touch "$out"
      '';
}
