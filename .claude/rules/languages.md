---
paths:
  - "**/*.py"
  - "**/*.sh"
  - "**/*.bats"
  - "**/*.hs"
---

## Languages for programs

- **Haskell first.** New code is Haskell, in the kernel, unless that is much
  more complex. That covers a new program, a hook or a check. Its types catch
  at build time what a script finds in production, and our Haskell shows far
  fewer bugs than our Python. How to build and test it:
  `.claude/rules/haskell.md`. Three packages are exceptions, and share no code
  with the kernel. `apps/olog` and `apps/same-kernel`: their tasks forbade any
  kernel diff. `apps/agent-context`: it started before the kernel's folder
  moves ended, and any flake can use it.
- **Python** is being sunset. Write no new Python, save Claude-Code-specific
  glue, such as code tied to Claude Code's own files, settings or hook
  payloads where the kernel does not fit. One exception: `backends/antigravity`,
  its hook translator, the check of its names, its launcher's arguments and
  supervisor, and its test programs. The shared
  hook dispatcher it calls in process is a Python module. Fix or extend an existing
  Python program where the task needs it, but do not rewrite it in Haskell
  out of scope: a migration is its own task.
- **Bash** only for very simple Nix-specific glue, such as a few lines in a
  derivation, a just recipe or a wrapper that sets the environment. Anything
  more complex, such as parsing, state or real logic, is a Haskell program. One
  exception: `backends/antigravity/relay`, which messages, wakes and replaces a
  lead. It is built on Claude Code's relay, which is Bash, and the kernel makes
  the decisions.
