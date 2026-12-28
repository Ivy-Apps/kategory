# shellcheck shell=bash
to_pick 0 'Not met'
state slice add F1 --unmet R1 'Fix hello.txt'
green_ci
refuse 'state record pick.loop --verdict R1=not-met' 'state record pick.final'
prompt_refused
