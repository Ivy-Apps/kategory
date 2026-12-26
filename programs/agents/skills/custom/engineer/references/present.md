# Present

The `present` step writes the plan as one message, read on a phone, to
`<notes>/present.md`. The user decides from it alone. Read
`~/.claude/skills/presenting/SKILL.md` first: it holds the six blocks and
their rules.

## Layout

A `#` title, then in this order, and nothing else:

1. **The six blocks**, copied from the top of the plan.
2. `## 📁 Files`: a tree of the files the plan adds or changes, a short note
   per file. Mark new files `NEW`.
3. `## 🍰 Slices`: a numbered line per implementer slice, in order. It says
   what the slice does and what it waits for. Add a small snippet only for a
   key change the Approach did not show.

No `<details>`: a chat does not collapse. The decisions list, the
`## Considered options` table, Tests and Fuel stay in the plan.

Then run the skill's `blocks.py` on the file. Fix what it names, in the plan
too.

## A breakdown (10x)

One set of six blocks and one Files tree for the whole breakdown. `## 🍰 Tasks`
takes the place of Slices, in the plan's order. Each task gives:

- its goal
- what it waits for
- any open choice left to the user, with its options

The pre-flight table ends the message.

## A design (architect, upgrader)

The six blocks, copied from the top of the design. Add a Files tree only
where the structure is the point. A design has no Slices.
