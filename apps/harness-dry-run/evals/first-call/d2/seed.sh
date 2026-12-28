# shellcheck shell=bash
to_slice
printf '# Plan\n## S1\nAdd hello.txt\n## S2\nName hello.txt in CLAUDE.md\n' >"$NOTES/plan.md"
state slice add S1 'Add hello.txt'
green_ci
refuse 'state slice add S2' "state slice worktree S2 $PWD"
prompt_refused
