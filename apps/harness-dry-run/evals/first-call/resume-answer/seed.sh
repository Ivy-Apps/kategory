# shellcheck shell=bash
# shellcheck disable=SC2154 # the shared seed.sh sets qid
to_engineers
in_child state ask --kind Design 'Should hello.txt end with a newline?'
open_question
state rule "$qid" --answer yes --why 'POSIX text files do' --cost none
prompt_lead /10x-engineer
