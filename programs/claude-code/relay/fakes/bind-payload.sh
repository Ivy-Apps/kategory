# shellcheck shell=bash
# bind-payload <session> <launch dir> <run dir> <printed>: the hook payload of
# <session>'s `state init` in <run dir>, which printed <printed>, run by a
# session launched in <launch dir>: `state-hook bind` binds the session to the
# run by it. Shared by the e2e.sh of the relay and of chief.
jq -n --arg session "$1" --arg launched "$2" --arg work "$3" --arg printed "$4" \
  '{session: $session, cwd: $launched, agent: null, lead_role: null, harness: "claude-code",
    transcript_path: "\($launched)/\($session).jsonl",
    launch_dir: $launched, event: "afterTool", tool: "shell", call: null,
    input: {command: "cd \($work) && state init", description: "start the run"},
    output: {stdout: "\($printed)\n", stderr: "", interrupted: false}, context: null}'
