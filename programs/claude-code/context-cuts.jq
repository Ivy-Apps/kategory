# The context cuts claude-factory and claude-kategory share (default.nix's
# factoryExtraSettings), each value written here by hand and never derived
# from the Nix attrs: removing a setting there must fail here, not remove its
# check too. The one exception is the telemetry env, `$telemetry`: its single
# source is telemetry.nix, which the settings and `state listener`'s port
# also read. Run on a settings file:
# `jq --argjson telemetry "$env" -f context-cuts.jq settings.json`.
# Prints nothing when every cut holds, else names each missing one on stderr
# and exits 1.
(.permissions.deny // []) as $deny
| (.autoMode.allow // []) as $allow
| .env as $settingsEnv
| [
    ["disableBundledSkills is not true", .disableBundledSkills == true],
    ["syncClaudeAiSkills is not false", .syncClaudeAiSkills == false],
    ["enableArtifact is not false", .enableArtifact == false],
    ["env CLAUDE_CODE_DISABLE_EXPLORE_PLAN_AGENTS is not \"1\"",
      .env.CLAUDE_CODE_DISABLE_EXPLORE_PLAN_AGENTS == "1"]
  ]
  # Each model request's usage, exported to `state listener`.
  + ($telemetry | to_entries
    | map(["env \(.key) is not \(.value | tojson)", $settingsEnv[.key] == .value]))
  + [
    # Leads send files to the user's phone with it.
    ["SendUserFile is denied", ($deny | any(. == "SendUserFile") | not)],
    ["autoMode.allow lacks \"$defaults\"", ($allow | any(. == "$defaults"))],
    ["autoMode.allow lacks a Researcher Spawns: entry",
      ($allow | any(startswith("Researcher Spawns:")))]
  ]
  + ([
      "mcp__claude-code-remote__*",
      "ScheduleWakeup",
      "ReadNotifications",
      "ReportFindings",
      "CronCreate",
      "CronDelete",
      "CronList",
      "EnterWorktree",
      "ExitWorktree",
      "NotebookEdit",
      "ListConnectors",
      "ListPlugins",
      "ListSkills",
      "SearchMcpRegistry",
      "SearchPlugins",
      "SearchSkills",
      "SuggestConnectors",
      "SuggestPluginInstall",
      "SuggestSkills"
    ]
    | map(. as $tool | ["\($tool) is not denied", ($deny | any(. == $tool))]))
| map(select(.[1] | not) | .[0])
| if . == [] then empty
  else "context cuts missing:\n" + join("\n") + "\n" | halt_error(1)
  end
