# shellcheck shell=bash
to_worker
back 'FAILED tests red' implementer --slice S1
green_ci
refuse 'state next' "printf 'READY\nBrief: v1\n' | state handback implementer --slice S1"
prompt_refused
