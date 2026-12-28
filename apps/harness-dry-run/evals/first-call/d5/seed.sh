# shellcheck shell=bash
to_pick 1 'Not met'
green_ci
refuse 'state slice add "<id>" --row 1.blockers.1 --unmet R1' 'state record pick.loop'
prompt_refused
