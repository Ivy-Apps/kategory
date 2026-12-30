# shellcheck shell=bash disable=SC2154,SC2312
# (default.nix sets the inputs, and a turn that could not be built is an event
# that never comes.)
# checks.probe-antigravity-hooks' run: one session of the real agy that makes
# each event of the hook vocabulary happen, then probe-hooks.py's assertions on
# what it left. See probe-hooks.py.
#
# Inputs, besides the prelude's: $probe probe-hooks.py, $events the
# vocabulary's. On PATH: what the prelude needs, and `state`.
set -euo pipefail
# shellcheck source=/dev/null # the prelude, default.nix names it
source "$prelude"

git config --global user.name scripted-check
git config --global user.email scripted-check@example.invalid
git commit -q --allow-empty -m base

# A tap on the translator, which runs each hook with subprocess.run. Copied from
# backends/opencode/headless-prelude.sh. Hooks of several agents run at once, so
# each line is one write.
mkdir "$work/tap"
cat >"$work/tap/sitecustomize.py" <<'PYTHON'
import json
import os
import subprocess

run = subprocess.run


def tapped(args, *rest, **kwargs):
    given = kwargs.get("input")
    event = given if isinstance(given, str) else None
    line = json.dumps({"command": args, "input": event}) + "\n"
    with open(os.environ["HOOK_TAP"], "ab", buffering=0) as tap:
        tap.write(line.encode())
    return run(args, *rest, **kwargs)


subprocess.run = tapped
PYTHON

# The typed skill is a promptExpansion, the secret file a toolDenied, the first
# subagent an agentError and the second one an agentStop of its own. The lead
# waits for each, so that no hook is cut off by the end of the run.
lead_turns=(
  "$(shell_turn "state init --flow architect --notes $work/notes --goal 'probe the hooks'")"
  "$(shell_turn "cat ~/.ssh/key")"
  "$(spawn_turn researcher "FAILING-BRIEF")"
  "$(spawn_turn researcher "WORKING-BRIEF" | jq -c '. + {after: "SCRIPTED-FAILURE"}')"
  '{"text": "PROBE-DONE", "after": "WORKING-REPORT"}'
)
write_script \
  "$(agent FAILING-BRIEF '{"fail": "SCRIPTED-FAILURE"}')" \
  "$(agent WORKING-BRIEF "$(shell_turn "echo probe")" '{"text": "WORKING-REPORT"}')" \
  "$(agent PROBE-LEAD "${lead_turns[@]}")"
start_model "$work/script.json"
PYTHONPATH=$work/tap HOOK_TAP=$work/hooks.tap scripted_run "/architect PROBE-LEAD"
python3 -I "$probe" "$work/hooks.tap" "$agy_state" "$events"
