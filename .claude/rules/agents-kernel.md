---
paths:
  - "kernel/**"
---

## The kernel favours the better design

**Backwards compatibility of the kernel's code, graphs and interfaces is not
important: make breaking changes confidently when they lead to a better
long-term design.**

- Every version of an event is read until the owner drops it. Each event
  carries its own `schema_version`. A new optional key is no bump. A removed,
  renamed or re-typed key bumps the type's version and adds one total
  upcaster. A renamed type adds an alias.
  Only a type that never reached main and has no row in a real store may
  change its v1 in place.
  Only the owner drops a version: `Dropped <reason>` replaces its upcaster
  for good, and its samples and those below it go (ADR 0023).
  A line the binary cannot read, a dropped one included, decodes to
  `Unknown`: dump, reports and SQL still read it, while append and resume
  refuse. Never edit or delete a stored event: a void is a new event.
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
  The exceptions, each named here and in its module:
  - `Facts.Usage.Data.Stored.Usage` holds each harness's token quirks and event
    names, and `Facts.Usage.Data.Stored.Codec` how Claude Code spells its usage
    event, so the `usage` rows mean one thing (ADR 0023).
  - `Run.Place` knows Claude Code's worktree layout and its remote control's
    `bridge-*` names, so a relayed agent starts where its rules load.
  - `Processes.Evals.View.Stream` reads Claude Code's transcript for the evals.
    Only `harness-eval` holds it, `state` does not.
  - `Processes.Relay.View.Herdr` speaks the socket of HERDR's terminal app,
    `Processes.Relay.View.Desktop` that of its desktop app, and
    `Processes.Relay.Logic.Carried` names the variables of both, to open the next
    agent's tab. Only `claude-kategory-relay` holds them. What it needs of Claude Code
    comes as data (`backends/claude-code/kategory-relay/`).
  - `Processes.Factory.View.Herdr` speaks HERDR's command line, to find, open
    and end the factory's tabs (ADR 0033). Only `kategory-factory` holds it. The
    names of Claude Code's programs come as data, in the file of `--data`.
- **The Haskell `state` code is the source of truth for the flow.** Nix
  holds only data that Haskell lacks: `frontend/flows/steps.nix` names
  no step's types or outcomes, which the kernel's layers already state.

## Total parsing of model output

**The kernel repairs what a model hands it, and logs each repair.** Weak
models mis-escape quotes and drop fields, and one bad escape must not lose a
real finding.

- Log each real repair as an observation, so the cause gets fixed
  ([RFC 9413 §5](https://www.rfc-editor.org/rfc/rfc9413#section-5)).
  Leniency nobody corrects makes errors permanent
  ([§4.1](https://www.rfc-editor.org/rfc/rfc9413#section-4.1)).

**Free text parses to a value, always. It is never refused.** It is the free
text of a hand-back, such as review findings, verifier verdicts and Exposure
words.

- Repair escapes, default a missing field and never reject on format alone.
- A missing or unparsed value falls to the quiet side: it never blocks.
- Property-test each parser on junk input: any text yields a value.

**Protocol input is repaired and accepted when its meaning is clear, and
refused only when it is not.** It is commands, outcome names and line 1.

- Clear means one legal reading. A repair never changes which command,
  outcome or verdict was meant.
- A refusal prints the line that fixes it.
- A repair prints the form the kernel read.
- The accepted forms are listed and tested
  ([RFC 9413 §2.3](https://www.rfc-editor.org/rfc/rfc9413#section-2.3)).
- This binds new and changed parsers. The existing ones still refuse until
  they are changed.
- A strict review run's closed hatches (ADR 0026) are no parsing, and stay.
