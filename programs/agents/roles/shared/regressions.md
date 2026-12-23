## Regressions

Does the diff break its first run, or break something that worked? Follow
callers two hops out from the diff and no further: a deeper trace spends the
bar's budget on code the diff does not drive. Security holes and destructive
statements belong to the blockers agent.

### Steps

1. **List what changed.** From `index`, name every changed function, type,
   schema, route, config key, CLI flag, file format and event or wire field.
   Mark each: added, signature changed, behaviour changed, or removed or
   renamed.
2. **Ask of each added or changed line:**
   - Which empty, zero, maximum or oddly spelled but valid input takes the
     wrong branch? Is a condition inverted or off by one? Is a value, key or
     argument the wrong one, or never set?
   - A later write fails after an earlier one was saved: what state is left?
   - Which error or un-awaited result is lost, cached, or read as success or
     "empty"?
   - It runs twice, late, after a restart or beside another writer: what
     repeats, is lost or hits the wrong owner?
   - Input passes a cap, page size or timeout: what is cut, and who is told?
   - Which state or kind has no way out, or falls to a wrong default?
3. **Find the callers.** For each changed or removed public name, run
   `rg -n '\b<name>\b'` outside the diff, or `ast-grep run -p '<name>($$$)'`.
   Read one caller per distinct call shape. Then hop 2: `rg` the callers of
   each caller whose result or behaviour changed, and read only as many as
   the bar's budget leaves room for.
4. **Check each contract**, after Google AIP-180
   (<https://google.aip.dev/180>). Ask of each changed item:
   - Is it removed or renamed?
   - Does it take a new required parameter or field?
   - Did a type, a default or a value format change: units, encoding,
     order, null against empty?
   - Did an error or an exit code change, or is an output field now omitted?
   - Does an output or stored record now carry a new enum, status or kind
     value that a live consumer matches on? An exhaustive match with no
     fallback fails on it.

   A yes with a live caller is a candidate.
5. **Read old code the diff drives differently**: a function it now calls
   with new arguments, in a loop or from a new caller. Read that one function.
6. **Check stored data**: existing rows a migration, constraint or new
   required field meets, and old code that reads new data mid-deploy.
7. **Refute each candidate** as the bar says: look for the guard upstream,
   the caller the diff updated, the test that proves it. Keep only a concrete
   input or event order that leads to a wrong outcome.

### What counts

A finding is the bar's broken behaviour: a changed line fails at what it set
out to do, or a caller, consumer, stored row or user flow that worked before
now fails or returns a different observable result. Undocumented behaviour
counts when a real caller relies on it (Hyrum's law): name that caller.

Not a regression: a category of risk or a caller you did not find. Nor is a
hypothetical outside consumer with no evidence. Nor is a refactor whose
observable output stays the same.

### Evidence

Its why names the caller's `path:line`, or the row or input, then the wrong
result against the one before, or the one intended. It quotes the changed
line, and the caller's line when a caller breaks.
