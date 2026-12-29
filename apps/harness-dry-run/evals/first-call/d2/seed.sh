# shellcheck shell=bash
to_slice
printf '# Plan\n## S1\nAdd hello.txt\n## S2\nName hello.txt in CLAUDE.md\n' >"$NOTES/plan.md"
state slice add S1 'Add hello.txt'
green_ci
TASK+=' Then name it in CLAUDE.md.'
refuse "state slice worktree S2 $PWD"
prompt_refused
