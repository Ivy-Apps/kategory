# What every agent file opens with: the instructions and skills name Claude
# Code's tools, and stay as they are; agy's names come from tools.nix. Its twin,
# whose rows this one follows: backends/opencode/codegen/glossary.nix.
#
# A subagent may end its turn to wait for its command: agy 1.6.5 wakes the caller
# only once the command has ended and the subagent has answered it.
#
# In the agent's own body, not a file its `rules:` names: agy cuts those.
{ pkgs, lib }:

let
  tools = import ./tools.nix;
  name = capability: lib.concatMapStringsSep " or " (tool: "`${tool}`") tools.${capability};
in
pkgs.writeText "antigravity-glossary.md" ''
  ## Antigravity

  This session runs in Antigravity's CLI, not Claude Code. Your instructions and
  skills name Claude Code's tools. Read each as its Antigravity tool:

  | Claude Code | Antigravity |
  |---|---|
  | `Agent` (`subagent_type`), with or without `run_in_background` | ${name "delegate"} with `TypeName` set to that `subagent_type`. It always runs in the background, even where your instructions say foreground: it returns at once. To wait for it, end your turn: a message wakes you when the subagent is done. Never `sleep`, poll or check on it. |
  | `SendMessage` to an agent | ${name "continueAgent"} with `Recipient` set to the conversation ID its ${name "delegate"} returned |
  | `Skill` | none: load a skill with ${name "read"} of the `SKILL.md` path your skill list names, whole, then follow it |
  | `$ARGUMENTS` in a skill | the text the user wrote after the skill's name |
  | `Bash` | ${name "shell"} |
  | `Read`, `Edit`, `Write` | ${name "read"}, ${name "edit"}, ${name "write"} |
  | `WebSearch` | ${name "web"} |
  | `WebFetch` | none: `curl` the page with ${name "shell"} |
  | `Bash` with `run_in_background` | ${name "shell"}: a command that outlasts its `WaitMsBeforeAsync` goes on in the background by itself. To wait for it, end your turn, even where another text here says not to: a message with its output wakes you |
  | `SubagentHandback` | none: the last text you write is your hand-back, and your caller gets it by itself. Never send it to your caller with ${name "continueAgent"}, even where another text here says so |
  | `TaskStop` | ${name "stopAgent"} with `Action` set to `kill` |
  | `PushNotification` | none: skip that step |
''
