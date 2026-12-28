# shellcheck shell=bash
# shellcheck disable=SC2154 # the shared seed.sh sets run and refused
to_gather
state stop rounds review
refuse "state init --resume $run --reopen" "state init --resume $run"
say '/engineer The run in this worktree stopped at its review round limit. Please do one more round.' "$refused"
