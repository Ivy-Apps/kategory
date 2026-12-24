# shellcheck shell=bash disable=SC2154 # $root is set by the e2e script that sources it
# bind_payload <session> <launch dir> <run dir> <printed>: the hook payload of
# <session>'s `state init` in <run dir>, which printed <printed>, run by a
# session launched in <launch dir>: it binds the session to the run.
bind_payload() {
  jq -n --arg session "$1" --arg launched "$2" --arg work "$3" --arg printed "$4" --arg transcript "$root/$1.jsonl" \
    '{session: $session, cwd: $launched, agent: null, lead_role: null, harness: "claude-code", transcript_path: $transcript,
      launch_dir: $launched, event: "afterTool", tool: "shell", call: null,
      input: {command: "cd \($work) && state init", description: "start the run"},
      output: {stdout: "\($printed)\n", stderr: "", interrupted: false}, context: null}'
}
