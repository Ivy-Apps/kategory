# shellcheck shell=bash
# shellcheck disable=SC2154 # the shared seed.sh sets qid
to_gather
state ask --kind Design 'Should hello.txt end with a newline?'
open_question
state answer "$qid" --park 'the user is away'
prompt_lead /engineer
