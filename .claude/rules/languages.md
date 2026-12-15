---
paths:
  - "**/*.py"
  - "**/*.sh"
  - "**/*.bats"
  - "**/*.hs"
---

## Languages for programs

- **Haskell** is the language for a new program, a hook or a check. Its
  types catch at build time what a script finds in production. How to build
  and test it: `.claude/rules/haskell.md`.
- **Python** is being sunset. Write no new Python. Fix or extend an existing
  Python program where the task needs it, but do not rewrite it in Haskell
  out of scope: a migration is its own task.
- **Bash** only for very simple Nix-specific glue, such as a few lines in a
  derivation, a just recipe or a wrapper that sets the environment. Anything
  more complex, such as parsing, state or real logic, is a Haskell program.
