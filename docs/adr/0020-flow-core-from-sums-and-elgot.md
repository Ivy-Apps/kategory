# The flow core: sums, cases, Elgot-shaped loops, step meters and effects

## Context

The flows grow: new blocks, new budgets, new needs from outside a run. A
new flow should be a few blocks in a row, and a new budget a meter on a
step, with no kernel enum to change. What a run needs from outside (an
agent's pick, a question, a wait on CI) should be in the flow's type, so
the compiler says who answers it. [ADR 0018](0018-category-model-haskell-state.md)
is the model this core serves.

## Decision

```haskell
engineer = Handle PickHandler
  (Do Fuel :> agree :> build :> review :> describe :> ship)
review = Fork reviews reviewRun :> Await reviews :> Do Judged :> fixReReview
fixReReview =
  Loop "fix" (sliced (Capped (upToByFuel 1 6 8) Refuse (Step PickRows))
                fixers FixSlice Fix
              :> Do ReReview)
```

### The core

- **A small core.** `Flow s i e o` (`Engine/Graph/Flow.hs`): `s` the
  structure (`Shape`), in `i`, an optional exit `e`, out `o`. These
  constructors and no others:

  | Word | Meaning |
  |---|---|
  | `Do s` | one step |
  | `Id` | no step |
  | `f :> g` | series; an exit of either side exits the whole |
  | `Case bs` | copairing: one branch per label of a `Sum`, in its order |
  | `Exit` | leave to the innermost `Catch` or `Loop`, by an exit of one type |
  | `Catch f` | the codiagonal: the exit goes on as the out, a sum exit summand by summand |
  | `Loop name f` | repeat until the body exits: the shape of Elgot iteration; the exit may be a sum |
  | `Capped limits atCap c` | a step, or a `Fork` of one, whose `Meter` spends a budget |
  | `Fork g f` | start `f` as a child in the typed group `g`, go on with the input |
  | `Await g` | wait for every open child of `g`: their results, in fork order |
  | `Each f` | `f` once per item of a list, in this run |
  | `Scope name f` | the body's states named `name/...` |
  | `Handle h f` | `h` answers one effect `f` raises; drawn as `f` |

- **Sums are labelled.** `Ty` has `Sum [(Symbol, Ty)]`. A step into a sum
  has one outcome per label; the label is its event name. `Case` takes
  branches indexed by the label list, so a missing or mislabelled branch is
  a compile error. An uncaught `Exit` is a compile error too. A step may
  also exit as a sum: one exit outcome per label (`ExitsOneOf`, leg
  `ExitedAs l`) beside its continuing one. A `Loop` or `Catch` around it
  has that sum as its out, so a `Case` after it takes each exit to its
  branch. `Exit` takes one type only: it would not say which summand.
- **The library builds the rest.** `Engine/Graph/Combinator.hs`:

  | Function | Term |
  |---|---|
  | `choice name bs` | `Do (Pick name) :> Case bs` |
  | `choiceLoop name enough actions` | `Loop name (choice name (enough :> Exit, actions...))` |
  | `skippable step skips`, `skippableBlock name skips f` | `Do (Skip name skips) :> Case (skip: Id, run: f)` |
  | `parallel g f` | `Each (Fork g f) :> Await g` |
  | `upTo n atCap c` | `Capped` with the same limit at every Fuel |
  | `upToByFuel low balanced max` | a limit per Fuel level |

  `Flows/Blocks/Logic/Block.hs` holds the blocks the named flows compose, such as
  `agree`, `gather`, `derisk`, `build`, `sliced`, `review`, `reviewRun`,
  `describe` and `ship`.
- **Budgets are step meters.** A step's `Meter` instance
  (`Engine/Graph/Meter.hs`) names its budget and says which outcome or
  question spends one. `Capped` gives the limit per Fuel as a
  `PerFuel Limit` and what happens at the cap (`AtCap`):

  | `AtCap` | At the cap |
  |---|---|
  | `Refuse` | the spend is refused; the agent takes another outcome |
  | `Stop` | the run stops unless it takes another outcome |
  | `Extend` | the user is asked whether to go on; `extend` grants the budget again |

  A step with no `Meter` cannot be capped (a compile error). `graph`
  refuses a `Loop` whose body caps no step. Every loop but a talk the user
  drives is bounded between overrides.
- **A pick and its action are two steps, two events.** The agent records
  the pick, `gather.research`, then the action's own event. The fold, the
  advice and the graph need no special case.
- **Hub rules are steps.** Every named flow opens with `Do Fuel`: the
  level is the event `fuel.set <level>`. The fold has no rule keyed by a
  state's name.
- **Optional blocks are `skippable`.** A `skip_<block>` state, its events
  `skip_<block>.skip` and `skip_<block>.run`. The run's Fuel says when
  `skip` is taken.
- **A fork must be awaited.** The graph refuses a `Fork` with any way out
  that passes no `Await` of its group (`NotAwaited`), and one state name
  drawn twice (`SameState`).
- **One ledger of open children**, keyed by a `ChildId` sum: a span id
  for a subagent, a run id for a child run. A subagent's entry opens at its
  `span_started` and closes at its `span_ended`. Meters only count spends.
- **Scoped names are the wire identity.** A step inside `Scope "s"`
  records `s/step.outcome`. A scope path is the free monoid on names.
- **No global enums.** Loops, skips, groups and choices are named by the
  term (`Name`). The step layers stay typed.

### Effects

- **An effect is what a run needs from outside the flow.**
  `type data Eff = PickE | AskE | AwaitE` (`Engine/Graph/Effect.hs`).
  Pick: the agent picks a branch. Ask: a question goes to the run's
  principal. Await: the run waits on a PR's CI or merge.
- **A step's type says what it raises.** Each step layer states
  `Raises s :: [Op]` (`Engine/Graph/Step.hs`), with
  `data OpOf text = Picks | Confirms text | Discusses | Awaits Waiting`.
  `EffOf` maps each to its effect: a Confirm or a Discuss is an Ask. Every
  step may also ask a question. A flow's `Effects s` collects them from
  its `Shape`, a forked child's included. There is no node per effect.
- **`Handle` takes one effect off.** `Handler` is a closed GADT naming who
  answers: `PickHandler`, `AskHandler`, `AwaitHandler`. A named flow is
  `Handle PickHandler (...)`. The role registry (`Run.Role`) is the one
  root: each registered flow sits under
  `Handle AskHandler (Handle AwaitHandler ...)`.
- **A whole flow handles every effect.** `SomeFlow` demands
  `Unhandled (Effects s) ~ '[]`; a flow that leaves one does not compile
  and names it: `A whole flow leaves effects unhandled: '[PickE]`.
- **Ask bubbles up.** A nested flow's question is the enclosing run's.
  `AskHandler` means the run's `Principal`, a runtime value: the user for a
  run of their own, the parent run for a linked child, which rules or
  forwards it. The child's lead keeps a `Design` or `Scope` question that its
  confirmed plan or brief settles, and rules it. A parent link is `InFan`
  (a fan-out's child, with or without a task) or `Direct` (`state init
  --parent <run>` at no fan-out). The answer goes down to that child only.
- **One pure handler per effect, for live and replay.** `Fold.handle ::
  Handler eff -> OpenGraph -> RunState -> Answering eff -> Either Refusal
  RunState`. Live turns a command into an event and appends it through
  `Fold.appendTo`, the same fold a replay runs, so both reach the same
  handler.
- **`Effects` is a flag set.** `type data Effs = Flags Bool Bool Bool`,
  one flag per `Eff`; a union is three `||`s. `Id` raises none, `:>` takes
  the union, and `Handle` removes its effect: a grading by the monoid of
  effect sets. This describes the types; it is not a tested law.

### Laws

The laws and their tests: [CATEGORY-THEORY, Flow](../harness/CATEGORY-THEORY.md#flow)
and [Fuel](../harness/CATEGORY-THEORY.md#fuel). Type rules are
should-not-typecheck cases in `FlowSpec` (a missing or mislabelled `Case`
branch, an uncaught `Exit`, an `Exit` of a sum, capping a step with no
meter, a whole flow with an unhandled effect). Graph rules are `Clash`es
in `GraphSpec` (`NotAwaited`, `SameState`, an unbounded loop, a `Refuse`
with no way out). `RoleSpec` pins each root's `Effects` as `'[]`;
`FoldSpec` pins that live appends reach the run the log replays.

Not claimed: `Loop` has the shape of Elgot iteration and its fixpoint law
is tested, but naturality, codiagonal and uniformity are not. `Case` is
copairing with beta and fusion tested; eta cannot be written.

## Consequences

- One generic graph part per constructor.
- `state next` names the place, each option with its command and where it
  goes, and the budgets used and left.
- The skills' states and Fuel tables render from the terms, so the skills
  cannot drift from them (`kernel/rendered.nix`).
- Adding an effect is a constructor of `Eff`, a flag in `Effs`, a
  `Handler` constructor and its arm in `Fold.handle`; the compiler names
  the rest. A step that raises a new operation says so in its layer's
  `Raises`, and every flow using it fails to compile until a `Handle`
  takes it.
- `Raises` is a list, so a step could raise two entry operations
  (`Confirms`, `Discusses`, `Awaits`). None does; the advice takes the
  first. A type-level guard would cost more than it saves.

## Considered options

- **Special blocks beside the core** (`Choice`, `Route`, `Opt`, `Par` as
  constructors, with hidden hub and fork steps). Rejected: each needed its
  own graph part, laws and fold rules. As library functions they inherit
  `Case`'s and `Loop`'s laws.
- **Loops with rounds.** Rejected for step meters: a round count is a
  second budget beside each step's, special-cased per loop, and a choice
  has no back edge to count. A meter bounds a loop and a choice alike.
- **Encode exits as a sum in the out type.** Rejected: every series would
  need a case to thread the exit, and `Loop` and `Catch` lose their plain
  laws. The exit stays its own index `e`.
- **Binary sums (`inl`, `inr`, `|||`).** Rejected: an n-way branch nests
  them, and the nesting is not the domain's. A labelled n-ary `Sum` names
  each branch by its event.
- **A class for what `Capped` takes.** Rejected for a closed GADT: a step
  or a `Fork` of one, the only two cases.
- **A `Perform` constructor per effect.** Rejected: a node would add a
  graph part, a catalog entry and a fold arm for what a step's type
  already says.
- **A per-step `Special` tag** (`AsksConfirm`, `AwaitsCi`, ...). Rejected:
  generic code read it outside the flow algebra; operations in `Raises`
  keep a step's needs in its type.
- **A `Live`/`Replay` source sum with a handler per mode.** Rejected: live
  already appends events through the replay fold, so one handler serves
  both.
- **`Effects` as a type-level list union by `If` and `Elem`.** Rejected:
  GHC's coercions grew with the whole flow's `Shape`, and `Run.Role`
  ran past 8.8G of heap. The flag set builds the library in 24s at 0.6G.
- **`Raises` as a closed type family.** Rejected: the pick and Fuel
  layers import `Engine.Graph.Flow`, which reads `Raises`, so one place
  naming every layer cannot import them back. It stays an associated
  family, as `Sig` is.
- **The name `Circuit`.** Rejected by the user: `Flow` stays.
