# Levels

The ladder the architect explains and designs on. The moves between its
levels. What an answer at each level shows. The levels are general:
they fit any task, not only code. One code case, from this repo's harness,
walks them at the end. A `State/...` path is under a feature dir of
`programs/agents/kernel/`, such as `run/` for `State/Run/Fold.hs`.

## The ladder

```text
Idea > Requirements > Principles > Information flow > Architecture > Implementation
```

`>` means more abstract: fewer constraints, so a bigger search space. More
information flows obey one set of principles than fit one architecture.

| Level | What it is | Question it answers | Label |
|---|---|---|---|
| Idea | what we imagine ("tell me the idea", "my idea is") | what is it for? | `idea` |
| Requirements | the task's requirements: what we need to achieve ("it needs to do X, Y, Z") | what must it do? | `requirements` |
| Principles | what we care about, and the laws they imply | what must stay true? | `principles` |
| Information flow | the raw information and how it moves, the paths it takes, regardless of the architecture | what moves where? | `information-flow` |
| Architecture | the layers, the relationships between layers, and the technical details | how is it organized? | `architecture` |
| Implementation | the concrete elements | how is it written? | `implementation` |

The label is what `state note|ask|artifact --label` takes for the level.

The order is partial inside a level: two flows can be incomparable. The
ladder orders kinds of description, not every pair of them.

"What's the design?" is answered in three parts, in this order. The Idea,
briefly. The key Principles. The Information flow, in more detail. The
`[Idea]` part opens with no move. The next two parts are `↓ refine`.

## Moves

| Move | Mark | Asks | Does |
|---|---|---|---|
| lift | ↑ | why? | from a lower level, the tightest description above that still covers it |
| refine | ↓ | how? | from a higher level, everything below that it allows |
| sideways | ↔ | how else? | the same level, another choice: compare on the same axes |

A move is relative to the previous answer's level. A first answer moves
from the level the user asked from.

Any jump is allowed, such as Idea straight to Implementation. A jump takes
↓ or ↑ by its direction and names both levels:
`[Implementation] ↓ refine (Idea -> Implementation)`.

**Mix levels when it explains better.** The levels are a vocabulary, not
a cage. Any answer or olog brief may mix them. It should when that shows
the insight, such as a why next to its how.

Each part of an answer sits under its own tag. Order the parts so the
insight reads best, in any direction. Code blocks and implementation
detail go in their own `[Implementation]` part. A Principles or
Information flow part may still show a short example snippet. An olog's boxes carry no tag: its
brief names the levels it may mix.

**Lift and refine are a Galois connection** (`lift ⊣ refine`), the
standard of abstract interpretation (Cousot and Cousot 1977):

```text
lift(c) ≤ a   ⇔   c ≤ refine(a)
```

The orders: on the lower level, sets of descriptions ordered by `⊆`. On
the upper level, descriptions ordered by "covers": `a ≤ a'` when `a'`
covers `a`. In words: the set `c` fits inside what `a` allows exactly when
`a` covers the best description of `c`.

- `lift(c)` drops exactly what the level above leaves free.
- `refine(a)` is everything the level above allows, its upper adjoint.
  Building picks one member of it. Refinement composes: steps chain.
- The laws follow: `lift;refine;lift = lift` and
  `refine;lift;refine = refine`.

**Round trips are unequal on purpose.** `c ⊆ refine(lift(c))`: refine
after lift gives back every sibling of `c` too. `lift(refine(a)) ≤ a`:
lift after refine may land tighter than `a`.

**The drift check** is the round trip. After building down, lift what was
built and compare it with where you started. Covered but tighter is
expected. Not covered is drift: the build left what the level above
allows, or that level was wrong.

Keep two kinds of arrow apart. Refine and lift are vertical: between
levels. An arrow inside one level, such as a step of an information flow,
is horizontal.

## The olog

The ladder as an olog (Spivak and Kent 2012, "Ologs"). A box is a type,
read "a/an ...". An arrow is a function, read as a sentence: each source
has exactly one target.

Only the up arrows are drawn. Each lower description lifts to exactly one
description above it, so each up arrow is a function. Labels, bottom to
top:

```text
an idea
  ↑ specifies
a set of requirements
  ↑ translates
a set of principles
  ↑ obeys
an information flow
  ↑ groups
an architecture
  ↑ realizes
an implementation
```

Read each arrow as a sentence:

- An implementation realizes an architecture.
- An architecture groups an information flow.
- An information flow obeys a set of principles.
- A set of principles translates a set of requirements.
- A set of requirements specifies an idea.

Refine, the move down, is named in this text and never drawn. One
architecture allows many implementations, so down is no function. It goes
to a set, `refine(a)`.

The olog has no equation: a chain has no parallel paths, so no two paths
can be declared equal. The Galois laws above live in this text, not in the
drawing.

## Category theory

| Concept | In category theory | In the levels |
|---|---|---|
| The ladder's order | a poset: a thin category, one chain | Idea > ... > Implementation |
| Lift, refine | a Galois connection `lift ⊣ refine` | the drift check |
| Olog | a category presented by types, aspects and facts (equal paths) | how an answer is drawn, often across levels |
| Set | types are sets, aspects are total functions | what an olog's boxes and arrows mean, whatever they name |
| Law | an equation every model must satisfy | a precise principle, in Principles |
| Data model | algebraic data types: sums and products | Implementation's data types |
| Zoom in | a functor sending each arrow to a path of finer arrows | one flow drawn again in more detail |
| Instance | a functor from the olog to sets: a table per type | the data a flow holds at one moment |

## Idea

What we imagine, in one sentence: what it is for. Answer with that
sentence and, when the user asks, one or two more on who it serves.

## Requirements

The task's requirements: what we need to achieve, like the requirements of
a Jira task. They are the run's requirement list.

- One line each, as the user would check it: "it needs to do X".
- A decision is a requirement with source `decision`. No separate
  decision log sits on the ladder.
- A repo's ADRs stay. A decision worth an ADR follows the shape in
  `~/.claude/skills/domain-modeling/ADR-FORMAT.md`: a title, Context,
  Decision, Consequences, then Considered options when a rejected option is
  worth knowing. Present tense, no Status, no History. A repo's own written
  ADR process wins.

In an answer, decisions are a table:

```text
| Decision | Over | Because | ADR |
```

## Principles

What we care about. Principles translate the requirements, and they imply
laws: laws live here.

One line each, in this shape:

```text
<headline>: <explanation>, <example>. (<code link> | n/a today)
```

- Mark each *(law)*, when it is stated as an equation, or *(guide)*, when
  it steers choices only.
- Mark *(added by architect)* each one you add. Confirm it with the user
  through `discuss` before a lower level relies on it.
- No ranking and no cap: list every important one. Missing one hides a
  core of the design.
- The example takes the form that fits: a sentence, a command, a snippet.

Lift a principle to a law when you can: a table of the principle and its
equation. Say what is not claimed too: a law the work does not promise.

## Information flow

The raw information and how it moves: the paths it takes, regardless of
the architecture. The user cares about this level most.

It is drawn as an olog, by Spivak's rules. A box is a type, an arrow a
function. Two equal paths are an equation below the picture. A box names a
thing the reader knows, in plain words. The flow obeys the principles: an
equation shows a law holding.

Answer with a text diagram of the olog, then its arrows read as
sentences. Add a drawn olog as the skill's Olog section says: only when a
picture helps or the user asks. Zoom in on one part with a second, finer
olog when asked.

## Architecture

The layers and the relationships between layers, plus the technical
details. It holds no flow: a flow lives one level up, and the architecture
groups it.

- **Layers:** a text diagram of what may depend on what, and the test that
  holds it.
- **Trace:** a table of which layer holds which part of the flow.
- **Technical details:** the task-specific choices that matter for the
  implementation, such as a technology fitted to a need. A table: need,
  fitted by, why it fits. A technology swap is a new "fitted by" with the
  flow unchanged.

Pick the parts the question needs. A general question gets all three.

## Implementation

The concrete elements. In code: data types, functions and configuration
entries.

Snippets from the code, each with its `path:line`. Show the signature
first, then the body only where the question needs it. A real command and
its output beats a description of it.

## A code case

One case walked up the ladder: how the `state` kernel keeps an agent run.

**[Implementation]** A run's events are one sum type, `data Event`
(`State/Run/Event.hs:262`). Its replay is a function:

```haskell
-- State/Run/Fold.hs:725
replay :: OpenGraph -> NonEmpty Envelope -> Either Refusal RunState
```

**↑ realizes [Architecture]** The kernel's layers, each importing only
itself or a layer below, held by `ArchitectureSpec`. `->` reads "imports":

```text
Cli -> Protocol -> Run -> Flow -> Category
```

`replay` sits in Run. IO lives only in Cli's effect shell. Technical
detail: the log is one append-only SQLite file, fitted to "durable, local,
no server" (ADR 0023).

**↑ groups [Information flow]** The olog the layers group
(`docs/adr/0014-pure-core-event-sourced-flow.md`):

```text
a state command ──is parsed into──► an event
an event        ──is appended to──► an event log
an event log    ──is folded into──► a run state or a refusal
a run state     ──gives───────────► a next action
```

Cli parses and appends, Run folds, Protocol advises.

**↑ obeys [Principles]**

- **A run is its log** *(law)*: what a run knows is a pure fold over its
  events, so the same log gives the same state:
  `fold (a <> b) = fold a >=> fold b`. (`State/Run/Fold.hs:824`)
- **Pure core, effects at the edge** *(guide)*: the functions that decide
  are pure; reading and writing happen in the shell.

**↑ translates [Requirements]**

- A fresh agent resumes a run from the store alone.
- A refused step says how to fix it.
- Decision: a pure fold over an event log, over a stored, mutable state.
  Source `decision`, ADR 0014.

**↑ specifies [Idea]** Any agent can pick up a run where the last one
stopped.

**↓ refine and the drift check.** `refine` of "a run is its log" allows
many flows:

- one replays the whole log on each command;
- another also reads projections rebuilt from it.

The build picked one member. Lift a later change to check it. A run-state
table updated in place beside the log lifts to "a run is its log and a
mutable copy". The principle does not cover that: it is drift. A projection rebuilt from the log lifts to
the principle again: covered, no drift.

## Sideways

A comparison is a table on the same axes for every option, at one level.
Give each option its honest weaknesses, ours too, and end with what to
borrow.

```text
| | Option A | Option B |
|---|---|---|
| <axis> | ... | ... |
| Weakness | ... | ... |
```
