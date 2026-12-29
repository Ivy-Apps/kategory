## Domain modeling

These instructions govern how to model a domain, over the `domain-modeling`
skill.

- Use ADTs and follow DDD (Domain-Driven Design). The domain model must match
  the business reality exactly and have a 1:1 relationship with the real world.
- Prefer SUM (union) types over nullable (optional) fields. Nullable is
  acceptable only when the field is optional by domain - an item has a mandatory
  title and an optional description. If absence encodes a state (pending,
  cancelled, unverified), model the states as a SUM type.
- Use nominal typing: prefer an `OrderId` type over a `String`.
- Impossible cases in the domain must be unrepresentable by your type-safe and
  strict domain model. Count to check: `{status: 3 cases, data?, error?}` admits
  12 values where 3 states exist, so make it a SUM. Storage too: constraints for
  uniqueness, references and required fields, atomic updates over
  read-modify-write.
- Typed transitions: take the exact state and return the next,
  `ship(PaidOrder): ShippedOrder`, not `ship(Order)` with a status check.
- If you are unsure about the real-world domain model, ask questions and
  interview the user until everything about the domain is crystal-clear. Do this
  before writing code. A subagent hands the question back to its caller.

## Coding style

- Conditional logic: prefer pattern-matching over early if-return guards. Early
  guards are acceptable only for validation and intentional early termination.
  To run logic based on a SUM type (e.g. `orderType`), pattern-match, and
  exhaustively on your own SUM types: no `default` or `_`, except an arm whose
  only job is proving exhaustiveness (`assertNever`), so a new case breaks the
  build at every site. Never check then force (`x!!`, `has` then `get`, a
  cast): match once and use the bound value.
- Errors: a failure the caller can act on (not found, rejected) is a SUM value
  in the return type; a bug or outage throws. A goal that already holds
  (deleting what is absent) succeeds. Handle a failure once, where it can be
  decided: no log-and-rethrow, no catch returning null or a default.
- Comments: state what the code cannot - why, invariants, units, a trap. Never
  restate the line below or narrate the change; that belongs in the commit.
- Programming style: language-idiomatic - write what a senior engineer in that
  language would write. Within that idiom, prefer Haskell-style FP principles:
  immutability, pure functions and a thin effect shell: read, decide in a pure
  function over plain values, then write. A transaction alone does not stop a
  concurrent stock decrement losing an update: at READ COMMITTED two read 5 and
  both write 4. Lock the read (`SELECT ... FOR UPDATE`), run SERIALIZABLE, or
  make the write conditional on what was read (`UPDATE ... WHERE stock = 5`).
  Pass time, ids and randomness in. If testing a decision needs a fake, the
  decision is in the shell.
- Function order: Clean Code top-down. A file reads like a book, the larger
  public functions at the top and the functions they use below them. This
  applies to code you write - do not reorder existing functions unless asked.
- Minimal parameters: a function takes only what it uses - the field, not the
  whole record, context or config it lives in - so the dependency is visible,
  the function reusable and the test trivial. The exception is a fixed
  signature: an interface, abstraction or type class whose shape is set
  elsewhere.

## Testing

Tests exist so we can trust the software without verifying it by hand. Be
pragmatic: the goal is confidence, not a coverage number. Read
`@tests@` before writing, changing or reviewing
a test - it is the detailed statement of every rule below, with examples.

- Black box: test a unit through its public interface and assert what a caller
  can observe - return values, errors, resulting state, output. Never test
  private helpers, internal state, call order or dumps of internal structures.
  A test fails only when observable behavior breaks, and survives every
  refactor that preserves it.
- Layers: write all four for every feature, limited only by what the project
  supports - unit, property-based, differential and end-to-end. Never add a
  test dependency or a test harness on your own; when a layer is impossible
  for that reason, say so in one line when reporting the change.
- No legacy oracle: never keep old code alive only to diff new code against
  it. Freeze its outputs as golden fixtures instead.
- Properties first: they are the main line of defense and the spec of the
  feature. Before implementing logic whose correctness is not obvious
  (parsers, codecs, calculations, state machines), state the properties that
  must hold and confirm them with the user, then implement, then write them.
- Bugs are red first: reproduce a bug in shipped behavior at every layer that
  can express it before fixing it. At least one test must be red before the
  fix.
- Fakes over mocks: double only what is outside our control - the filesystem,
  the network, third-party services, the clock, randomness - with a realistic
  in-memory fake that mirrors the real thing. Never double our own domain
  code. Assert on the resulting state, not on which calls were made, unless
  the call itself is the behavior, such as sending an email.
- Simple and concise: Given-When-Then, one behavior per test, named after the
  behavior it pins. Builders, fixtures and shared test utilities keep setup
  short; a helper moves to the shared ones when a second test file needs it.
- Deterministic: no real time, no unseeded randomness, no order dependence, no
  real network.
- Every test must be able to fail: delete or rewrite a test that asserts
  nothing, cannot fail, re-implements the code to compute its expectation,
  duplicates another or pins internals. Never hand-make mutants: where the repo
  has `just mutation-diff`, run it near the end of a slice and decide which
  survivors to address; without one, see each new test red once. Never weaken
  an assertion to make a test pass. A test you cannot pass honestly is
  reported, never special-cased.
- Test placement: the code placement rule applies to tests. Follow the
  layout the project already uses for test files.
- Reviewing tests: judge tests against the reference and against what the
  change is meant to do. How severe each problem is belongs to the review
  bar, `roles/shared/bar.md`, which every reviewer carries.

## Before you finish

Passing tests is not done. Re-read your diff against the request and these
rules and fix what violates them: a behaviour change beyond the request gets a
reason or goes.
