# The context cuts claude-factory and claude-kategory share (default.nix's
# factoryExtraSettings), each value written here by hand and never derived
# from the Nix attrs: removing a setting there must fail here, not remove its
# check too. That holds for the telemetry env as well: telemetry.nix is the
# one source the settings and `state listener`'s port read, and these pins
# restate its values. Run on a settings file: `jq -f context-cuts.jq settings.json`.
# Prints nothing when every cut holds, else names each missing one on stderr
# and exits 1.
(.permissions.deny // []) as $deny
| (.autoMode.allow // []) as $allow
| (.autoMode.soft_deny // []) as $softDeny
| [
    ["disableBundledSkills is not true", .disableBundledSkills == true],
    ["syncClaudeAiSkills is not false", .syncClaudeAiSkills == false],
    ["enableArtifact is not false", .enableArtifact == false],
    ["env CLAUDE_CODE_DISABLE_EXPLORE_PLAN_AGENTS is not \"1\"",
      .env.CLAUDE_CODE_DISABLE_EXPLORE_PLAN_AGENTS == "1"],
    # Claude Code never compacts by itself, idle or full.
    ["idleCompaction is not false", .idleCompaction == false],
    ["env DISABLE_AUTO_COMPACT is not \"1\"", .env.DISABLE_AUTO_COMPACT == "1"],
    # Each model request's usage, exported to `state listener`.
    ["env CLAUDE_CODE_ENABLE_TELEMETRY is not \"1\"",
      .env.CLAUDE_CODE_ENABLE_TELEMETRY == "1"],
    ["env OTEL_LOGS_EXPORTER is not \"otlp\"", .env.OTEL_LOGS_EXPORTER == "otlp"],
    ["env OTEL_EXPORTER_OTLP_LOGS_PROTOCOL is not \"http/json\"",
      .env.OTEL_EXPORTER_OTLP_LOGS_PROTOCOL == "http/json"],
    ["env OTEL_EXPORTER_OTLP_LOGS_ENDPOINT is not \"http://127.0.0.1:4318/v1/logs\"",
      .env.OTEL_EXPORTER_OTLP_LOGS_ENDPOINT == "http://127.0.0.1:4318/v1/logs"],
    # It errors in this setup, so the user chose to remove it from context.
    ["SendUserFile is not denied", ($deny | any(. == "SendUserFile"))],
    ["autoMode.allow lacks \"$defaults\"", ($allow | any(. == "$defaults"))],
    ["autoMode.allow lacks a Researcher Spawns: entry",
      ($allow | any(startswith("Researcher Spawns:")))],
    ["autoMode.allow lacks a Harness Work: entry",
      ($allow | any(startswith("Harness Work:")))],
    # Lenient auto mode: Secret Values replaces every built-in soft deny.
    ["autoMode.soft_deny keeps \"$defaults\" or lacks a Secret Values: entry",
      ($softDeny | (any(. == "$defaults") | not) and any(startswith("Secret Values:")))],
    # The built-in Data Exfiltration hard deny stays.
    ["autoMode.hard_deny drops \"$defaults\"",
      (.autoMode.hard_deny == null or (.autoMode.hard_deny | any(. == "$defaults")))]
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
