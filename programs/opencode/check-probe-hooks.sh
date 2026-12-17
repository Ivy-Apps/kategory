# shellcheck shell=bash disable=SC2154 # default.nix sets the inputs
# checks.probe-opencode-hooks' run: opencode-kategory-review ($kategory)
# offline against the scripted model on probe-hooks.py's script, then
# probe-hooks.py's assertions on what it left. See probe-hooks.py.
set -euo pipefail
# shellcheck source=/dev/null # the prelude, default.nix names it
source "$prelude"

mkdir -p "$HOME/project"
cd "$HOME/project"
python3 -I "$probe" script "$lead_model" "$worker_model" >"$work/script.json"
start_model "$work/script.json"
scripted_run "$kategory" "run the scripted probe"
python3 -I "$probe" check "$work/hooks.tap" \
  "$HOME/.opencode-kategory-review/data/opencode/opencode.db" "$events"
