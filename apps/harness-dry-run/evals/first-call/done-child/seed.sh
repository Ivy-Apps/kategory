# shellcheck shell=bash
to_ci --child
green_ci
state record await_ci.green
state next
gh pr ready 1
state record ready.done "$PR"
state record gaps.done
prompt_over /engineer "$KID"
