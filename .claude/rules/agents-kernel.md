---
paths:
  - "programs/agents/kernel/**"
---

## The kernel favours the better design

**Backwards compatibility of the kernel's code, graphs and interfaces is not
important: make breaking changes confidently when they lead to a better
long-term design.**

- Event logs replay forever. Each event carries its own `schema_version`. A
  new optional key is no bump. A removed, renamed or re-typed key bumps the
  type's version and adds one total upcaster. A renamed type adds an alias.
  Only a type that never reached main and has no row in a real store may
  change its v1 in place.
  A line the binary cannot read decodes to `Unknown`: dump, reports and SQL
  still read it, while append and resume refuse. Never edit or delete a
  stored event: a void is a new event.
- Prefer general, category-theory-aligned designs (sums, cases, Elgot
  iteration and their laws) over special-case building blocks. The model,
  the flow core and its effects are ADRs 0018 and 0020, the event store
  ADR 0023, the work graph ADR 0024: ADR 0, `docs/adr/0000-index.md`,
  lists them all.
- Example: `Choice` and `Route` were once constructors, kept partly for log
  and graph compatibility. ADR 0020 dropped them for `choice` and
  `choiceLoop` built from `Case`, `Exit` and `Loop`.
- How the harness works, for people and agents: `docs/harness/` (README,
  ARCHITECTURE, FLOWS, CATEGORY-THEORY).
- `state` keeps a **necessary and sufficient** command set: every command
  the flows need, nothing more. Each command's output carries
  the context to act on it, so an agent drives `state` from its output alone.
- **Vendor-free**: `state` knows nothing of the harness running the agents
  (Claude Code, OpenCode, Codex). It is as helpful as its own data allows:
  run logs, events, timestamps. Harness-specific code lives in a backend.
  One exception: `State.Protocol.Usage` holds each harness's token quirks
  and event names, so the `usage` rows mean one thing (ADR 0023).
- **The Haskell `state` code is the source of truth for the flow.** Nix
  holds only data that Haskell lacks: `flows/steps.nix` names no step's
  types or outcomes, which the kernel's layers already state.

## Total parsing of model output

**Free text a model hands back parses to a value, always.** Weak models
mis-escape quotes and drop fields, and one bad escape must not lose a real
finding.

- Scope: the free text of a hand-back, such as review findings, verifier
  verdicts and Exposure words. Protocol input keeps its refusals: commands,
  outcome names, line 1 and a strict run's hatches (ADR 0026).
- Repair escapes, default a missing field and never reject on format alone
  ([RFC 9413 §4.1](https://www.rfc-editor.org/rfc/rfc9413#section-4.1)
  says why).
- Log each real repair as an observation, so the cause gets fixed
  ([RFC 9413 §5](https://www.rfc-editor.org/rfc/rfc9413#section-5)).
- A missing or unparsed value falls to the quiet side: it never blocks.
- Property-test each parser on junk input: any text yields a value.
