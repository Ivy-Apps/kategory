---
name: deep-security
description: The DEEP security checklists of a code review - common attacks, CI, auth, databases and secrets - each with its greps and checklist. Read by path at the sensitive tier, when a blockers reviewer's instructions or a verifier's brief name a reference and when to read it.
disable-model-invocation: true
---

# Deep security

Five checklists for a sensitive diff, read at DEEP depth before the
Blockers sweep. The blockers reviewer's instructions and a verifier's brief
name each one by path, with when to read it. Read `common-attacks.md` first,
then each whose "read when" matches the diff, each once. The list lives in
`references.nix` beside this file. With neither, read that
list: each entry names a file in `references/` and when to read it.

After the sweep, each one runs its greps on `$D/diff`, then walks its
checklist. A hit you cannot refute is a blocker, as the Blockers text in
your instructions says.

`references/api-standards.md` is outside that list and its blocker rule:
the regressions-reviewer reads it, as its role says.
