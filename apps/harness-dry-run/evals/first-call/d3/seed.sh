# shellcheck shell=bash
# shellcheck disable=SC2154 # the shared seed.sh sets qid
to_gather
state record gather.research
state record gather/research.spawned
back 'NEEDS_DECISION Rotate the key?' researcher
state ask --kind Security --from researcher 'Rotate the leaked key?'
open_question
refuse "state forward $qid --raise security" "state rule $qid --answer yes --why w --cost none"
prompt_refused
