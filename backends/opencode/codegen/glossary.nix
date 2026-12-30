# The AGENTS.md every session reads: the instructions and skills name Claude
# Code's tools, and stay as they are; OpenCode's names come from tools.nix.
{ pkgs, lib }:

let
  tools = import ./tools.nix;
  name = capability: lib.concatMapStringsSep " or " (tool: "`${tool}`") tools.${capability}.tools;
in
pkgs.writeText "opencode-glossary.md" ''
  ## OpenCode

  This session runs in OpenCode, not Claude Code. Your instructions and skills
  name Claude Code's tools. Read each as its OpenCode tool:

  | Claude Code | OpenCode |
  |---|---|
  | `Agent` (`subagent_type`), with or without `run_in_background` | ${name "delegate"} with `agent` set to that `subagent_type`. It always runs in the background, even where your instructions say foreground: it returns at once. To wait for it, end your turn: a `<background-result>` message wakes you each time the subagent goes idle, a resumed one too. Never `sleep`, poll or check on it. |
  | `SendMessage` to an agent | ${name "delegate"} with that agent's `sessionID` |
  | `Skill` | ${name "skill"} |
  | `Bash` | ${name "shell"} |
  | `Read`, `Edit`, `Write` | ${name "read"}, ${name "edit"}, ${name "write"} |
  | `WebFetch`, `WebSearch` | ${name "web"} |
  | `Bash` with `run_in_background` | ${name "shell"} in the foreground, with a timeout |
  | `SubagentHandback` | none: your last reply is your hand-back, so never end your turn while your shell still runs in the background, even where your instructions say so. Keep it out of there: run a long command as `timeout 590 <command>`, with ${name "shell"}'s `timeout` at 600000 |
  | `TaskStop` | none: no agent can stop another |
  | `PushNotification` | none: skip that step |

  A wait such as `pr-ci-wait` runs in the foreground, with a timeout.
''
