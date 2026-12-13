# Vision overrides

Our changes to the upstream vision skill, `~/.claude/skills/vision/SKILL.md`
(kunchenguid/vision). Line numbers cite that file at blob `ff0a3820`. Where
this file and upstream differ, this file wins. Everything it does not
override stands as written.

## VISION.md mode, always

Replaces the vision document choice (lines 20-27) and Step 2's target pick
(lines 117-137).

- The vision document is always a root VISION.md. Never create or edit
  STRATEGY.md.
- An existing STRATEGY.md, Vision section included, is evidence. Read it
  like the README.
- Hard rule 10 (lines 84-88) and Step 7's section mode (lines 224-241) do
  not apply.

## A bare repo gets an interview-only draft

Replaces the Host requirement stop (lines 38-40), hard rule 1 (lines 48-51)
and Step 4's evidence rule (line 176).

- With history, mine it as Step 3 says.
- With no readable history, do not stop. Draft from the owner's answers
  alone, and tell the owner the draft is interview-only.
- Every line still traces to evidence or to an answer the owner gave.
  Never invent the owner's values, PRs or commits.

## No review board

Replaces the lavish-axi launch (lines 42-44), hard rule 6 (lines 67-72) and
Step 6 (lines 196-217).

- Run no `npx` and no board. The chat is the review surface.
- Show the full draft in the chat.
- Ask the hypotheticals one card at a time, each a question that ends your
  turn, as `~/.claude/skills/grilling/SKILL.md` asks. A card keeps its
  upstream format (lines 190-192).
- After each verdict, fold the reasoning into the draft. Reply with one
  changelog line per verdict, as Step 6 says.

## The upgrader commits nothing

Replaces Step 7's write (line 223).

- The result is the approved VISION.md text. The upgrader puts it verbatim
  into the epic issue, and the 10x's task 6 commits it.
- The owner approves in words. Silence is not approval.

## What stays

- Hard rules 2-5 and 7-9, delta mode, the 8-12 hypotheticals and their
  quality gate.
- The anatomy (lines 100-115) and the from-scratch template (lines
  247-269): 40-70 lines, a three-line opener, 3-6 principle sections, a
  Scope section with concrete non-goals, then the align and resist pair.
- The pre-flight and pre-approval checklists, and Migration.
