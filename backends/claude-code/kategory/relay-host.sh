# shellcheck shell=bash
# Names the relay that opens the next session after a context handover, only
# where it can open one the user sees: in a tab of HERDR. The terminal app sets
# HERDR_PANE_ID there, the desktop app HC_TERMINAL_ID. Elsewhere none is named,
# so a handover prints the resume line. A value the user set is kept, an empty
# one too: it turns the relay off. A variable leaked out of HERDR does no harm:
# the relay asks each app itself whether it runs in that tab.

if [[ -n ${HERDR_PANE_ID:-}${HC_TERMINAL_ID:-} && -z ${AGENT_RELAY+x} ]]; then
  export AGENT_RELAY=claude-kategory-relay
fi
