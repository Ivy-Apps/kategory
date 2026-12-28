## Structuring code

- Code placement: feature-specific code goes in a feature-specific directory
  and is never shared; feature-agnostic, re-usable code goes in a shared
  directory, which holds nothing else. When unsure which it is, ask.
- Small and deep modules: a module hides a lot of behavior behind a small
  interface. The interface is everything a caller must know - signatures,
  invariants, error modes - so depth is a property of the interface, not of
  the line count behind it. Prefer few, deep modules over many shallow
  pass-throughs. Split by the knowledge hidden, never by execution order: if one
  format or rule change touches two modules, merge them or move the knowledge.
- Deletion test: imagine deleting a module. If its complexity vanishes, it was
  a pass-through - inline it. If the complexity reappears across its callers, it
  earned its keep.
- Seams: one adapter behind an abstraction is a hypothetical seam, two is a real
  one. Do not introduce an abstraction for a single implementation unless a
  second is concretely planned.
