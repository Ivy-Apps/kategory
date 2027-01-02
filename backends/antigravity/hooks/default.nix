# One flavor's hooks: what runs for each agy event, and the files of the config
# folder that say so.
#
#   hooks/<role>/hooks.json   agy's own format, one per agent file: agy tells a
#                             hook no role, so its line names it
#   hooks/config.json         what the translator reads (agy_hook.py)
#   kit/hooks.json, kit/hook  UserPromptSubmit, which only a plugin's hooks in
#                             the portable format get
#   env.sh                    BASH_ENV of agy: no shell command runs unless the
#                             hooks do, and the first saves agy's address
#
# Paths into the folder are spelled @out@, for its build to fill in.
{
  pkgs,
  lib,
  agents,
  # What secret-paths.nix gives.
  secretPaths,
  # The folded profile's hooks.
  hooks,
  # The flavor's rosters.json.
  rostersFile,
  # Whether its agents get the project's own rules.
  projectRules,
  # ../relay/wake.nix, which a lead's Stop starts.
  wake,
}:

let
  inherit (import ../budget { inherit lib; }) limits;
  shellCheck = import ../../../tools/shell-check { inherit pkgs; };

  adapter = import ./adapter.nix {
    inherit pkgs;
    agentHook = agents.hooks.module;
    inherit (agents.ctx) ruleMatch;
    tools = import ../codegen/tools.nix;
  };
  guarded = import ./guards.nix {
    inherit
      pkgs
      lib
      agents
      rostersFile
      secretPaths
      ;
    inherit (adapter) modules;
  };
  # The translator, and what it reads: the profile's hooks, this backend's guards
  # before them.
  hookAdapter = {
    inherit (adapter) bin;
    config = json "config.json" {
      inherit (adapter) toolsFile;
      manifest = agents.hooks.manifest (guarded hooks);
      inherit projectRules;
      skillsDir = "@out@/kit/skills";
      stepBytes = limits.injectedStepBytes;
      inherit (limits) ruleFileBytes answerBytes;
      readLines = limits.read.lines;
      wake = lib.getExe wake;
    };
  };

  # In seconds. agy lets the tool run when a hook takes longer than
  # `hookTimeout`. So the translator is stopped after `limit`, killed `grace`
  # later, and `margin` is left to answer for it.
  # `firstAnswer`: how long the first hooks of a conversation may take, which are
  # two that agy runs one after the other. The rest is for agy itself.
  timing = timingOf 120 // {
    firstAnswer = 2 * timing.hookTimeout + 10;
  };
  # agy gives a hook of the portable format 30 s, whatever it says.
  promptTiming = timingOf 30;
  timingOf =
    hookTimeout:
    let
      grace = 5;
      margin = hookTimeout / 8;
    in
    {
      inherit hookTimeout grace margin;
      limit = hookTimeout - grace - margin;
    };

  # `lead`, not the lead's name: that one follows from the build, and so from
  # these files.
  files =
    lib.mapAttrs' (role: _: lib.nameValuePair "hooks/${role}/hooks.json" (nativeHooks role)) (
      agents.roles // { lead = { }; }
    )
    // {
      "hooks/config.json" = hookAdapter.config;
      "kit/hooks.json" = json "hooks.json" {
        "$schema" = "https://agent-plugins.org/schemas/1.1.0/hooks.schema.json";
        # agy skips an absolute path here.
        hooks.UserPromptSubmit = [ { command = "./hook"; } ];
      };
      "kit/hook" = promptHook;
      "env.sh" = ./env.sh;
    };

  nativeHooks =
    role:
    let
      hook = event: {
        type = "command";
        command = hookLine timing role event;
        timeout = timing.hookTimeout;
      };
      onAnyTool = event: [
        {
          matcher = "*";
          hooks = [ (hook event) ];
        }
      ];
    in
    json "${role}-hooks.json" {
      kategory = {
        SessionStart = [ (hook "SessionStart") ];
        PreInvocation = [ (hook "PreInvocation") ];
        PreToolUse = onAnyTool "PreToolUse";
        PostToolUse = onAnyTool "PostToolUse";
        Stop = [ (hook "Stop") ];
      };
    };

  # Every agent shares the plugin, so this one is told no role: it speaks for
  # the session's own agent, which alone gets a prompt. `sh`, as bash would read
  # BASH_ENV before line 1. A failure must not stop the user's prompt.
  promptHook = pkgs.writeScript "antigravity-prompt-hook" ''
    #!${pkgs.bash}/bin/sh
    ${hookLine promptTiming "lead" "UserPromptSubmit"} || true
  '';

  # hook-wrapper.sh on the translator, for `sh`. bash sources BASH_ENV before
  # the wrapper's first line, and env.sh would end the first hook of a launch.
  hookLine =
    { limit, grace, ... }:
    role: event:
    "unset BASH_ENV; "
    + lib.escapeShellArgs [
      (lib.getExe wrapper)
      limit
      grace
      limits.hookOutputBytes
      (lib.getExe hookAdapter.bin)
      "@out@/hooks/config.json"
      role
      event
    ]
    # Any other event fails with no answer, which is right.
    + lib.optionalString (event == "PreToolUse") " || printf '%s\\n' ${lib.escapeShellArg lastDeny}";

  wrapper = shellCheck.writeShellApplication {
    name = "hook-wrapper";
    runtimeInputs = [
      pkgs.coreutils
      pkgs.jq
    ];
    text = builtins.readFile ./hook-wrapper.sh;
  };

  # What agy gets when the wrapper is missing or has no clear answer.
  lastDeny = builtins.toJSON {
    decision = "deny";
    reason = "Blocked: the harness's hook gave no answer, so no tool may run. Try once more. If it fails again, stop and tell the user.";
  };

  json = name: value: pkgs.writeText name (builtins.toJSON value);
in
{
  inherit
    files
    hookAdapter
    timing
    promptTiming
    ;
  # The launcher's programs import them too.
  inherit (adapter) modules;
}
