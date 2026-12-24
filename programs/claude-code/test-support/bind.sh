# shellcheck shell=bash
# What the end-to-end scripts share, sourced by each: the session bound to a
# run.

# bind_payload <session> <launch dir> <run dir> <printed>: the hook payload of
# <session>'s `state init` in <run dir>, which printed <printed>, run by a
# session launched in <launch dir>: it binds the session to the run.
# Its transcript is where Claude Code keeps it, under $CLAUDE_CONFIG_DIR.
bind_payload() {
  jq -n --arg session "$1" --arg launched "$2" --arg work "$3" --arg printed "$4" \
    --arg transcript "$CLAUDE_CONFIG_DIR/projects/p/$1.jsonl" \
    '{session: $session, cwd: $launched, agent: null, lead_role: null, harness: "claude-code", transcript_path: $transcript,
      launch_dir: $launched, event: "afterTool", tool: "shell", call: null,
      input: {command: "cd \($work) && state init", description: "start the run"},
      output: {stdout: "\($printed)\n", stderr: "", interrupted: false}, context: null}'
}
