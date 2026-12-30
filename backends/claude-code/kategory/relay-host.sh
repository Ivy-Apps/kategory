# shellcheck shell=bash
# Names the relay that opens the next session after a context handover, only
# where it can open one the user sees: in a tab of HERDR, which sets
# HERDR_PANE_ID there. Elsewhere none is named, so a handover prints the
# resume line. A value the user set is kept, an empty one too: it turns the
# relay off. A variable leaked out of HERDR does no harm: the relay asks HERDR
# itself whether it runs in that pane.

if [[ -n ${HERDR_PANE_ID:-} && -z ${AGENT_RELAY+x} ]]; then
  export AGENT_RELAY=claude-kategory-relay
fi
