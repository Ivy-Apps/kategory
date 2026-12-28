---
name: presenting
description: How to show a person a change - a plan, a design, finished work or a short message about one. Six blocks, their rules, two samples and a check. Use before you write any of these.
---

# Presenting a change

The reader must be able to replay it in their head from end to end. Then they
can judge if it makes sense.

## The six blocks

Always all six: What, Approach, Risks, Key acceptance criteria, Trade-offs, Known gaps.
Each is a `##` heading, unless a pull request collapses it. `None` means "I looked and found none".

- **🎯 What:** what changes for the reader, and how it was before. One or two
  sentences.
- **🧭 Approach:** the most important block. Big change or tiny, it opens with the
  key piece, in a line or two: the one real thing that makes the change happen,
  and what is different about it now. The reader cannot replay the change without
  it. Give its essence, not the implementation details. If only instructions do
  it, say so. Example: "The command is still `chief archive <run>`. It no longer
  refuses an open PR, because we removed that check."

  The block has five parts. A tiny change needs only a few sentences and no
  parts:
  1. The opening above, plus one sentence on why it works.
  2. 🚧 Before: what was not possible or not good, and what exactly stopped it.
  3. 🔧 What we change: each piece and what it does, with a short real excerpt
     of the key parts.
  4. ⛓️ End to end: the chain from what sets it off to the result. Each hop names
     the real part that does it.
  5. 🔒 What keeps it safe, where it matters: what is enforced, what is only
     text.
- **🔴 Risks:** what can go wrong for the reader if they say yes.
- **✅ Key acceptance criteria:** only those the reader cares about most.
- **⚖️ Trade-offs:** a price paid for sure.
- **🕳️ Known gaps:** what is left undone. What the change leaves out on purpose
  starts with `Out of scope:`.

A short message keeps the six `##` headings, with a line or a few bullets under
each, then the link. One set per change, shortened from its full text. If that
text lacks the blocks, fill them from its facts and the diff.

## Rules

- One paragraph or list per moving part. The bold leads alone tell the story.
- Name each choice the user made or would argue about. Leave out the rest.
- Make a choice concrete: a real name or a tiny code example, never "better
  style". The case decides which details matter.
- The reader does not know the code. Explain each inner name or leave it out:
  one plain sentence and a small example of its parts, such as `engineer: interview → plan → build`.
- Draw a small diagram when the order or the relation is the point. Put it
  where it explains, with one plain sentence on what it shows.
- Say nothing twice. Only a full acceptance criteria list repeats the key ones.
- State as a fact only what is enforced or checked. Say so when only text asks
  for it.
- Take each claim from the code or a source. Research a missing fact first.
  Never leave a hole, never guess.
- Never write what CI shows, such as "20 tests passed", anywhere.
- No file lists, task lists or step numbers in the blocks. A file tree only
  when the structure is the point.
- Never describe in public a security hole an attacker can still use. Tell the
  user in the session. Where it is a block's only entry, write
  `Told in the session.` there, never `None`. Any other limit is an ordinary
  known gap: tell it openly.
- Put a blank line around each table, list and code block.

## Check

`python3 -I ~/.claude/skills/presenting/scripts/blocks.py <file>` names each
block that is missing, doubled or out of order. Run it on a text you wrote to a
file, unless the repository's own format sets the layout.

## Sample: a big change

````markdown
# Chief deploys on your word

## 🎯 What

You tell chief "deploy", and it does the rest. Before, you opened the admin session and started the deploy yourself.

## 🧭 Approach

The key piece is a new command, `chief admin`. It starts the admin agent, which could already ask for a deploy. Chief itself gets no new power.

**🚧 Before: what stopped chief**

- **No command:** `chief start` only works in a git repository on GitHub. Admin lives in `~/admin`, a plain folder.
- **No permission:** the auto mode check allows chief to start sessions only in the listed ways, and admin was not one.
- **No feedback:** chief could not tell if a deploy had worked.

**🔧 What we change**

| Piece | What it does |
|---|---|
| `chief admin` | New command that starts the admin session |
| `adminFolder` | Nix setting that tells it where admin lives |
| Chief's job text | Lets the auto mode check accept it |
| `factory-ctl wait-deploy` | New command that tells chief the result |
| `factory-apply-setup` | Writes fresh agent settings on each deploy |

The key Nix parts, shortened:

```nix
# where `chief admin` starts its session
adminFolder = "${homeDirectory}/admin";

# what chief may run without asking
permissions.allow = [
  "Bash(chief *)"                    # older
  "Bash(factory-ctl wait-deploy *)"  # new
];
```

**⛓️ End to end**

One word from you starts this chain:

```text
You: "deploy"
 ↓
chief         `chief admin --order <message>`
 ↓
tmux          starts Claude in ~/admin, so it
              survives a chief restart
 ↓
admin         runs `factory-ctl deploy`
 ↓
GitHub        checks CI is green on main,
              then posts a deploy request
 ↓
root timer    looks for one every minute
 ↓
root service  newest commit of main? → build
              → switch → healthy?
              keep : roll back
 ↓
chief         `wait-deploy` reads: success
```

**The trick:** no agent ever becomes root. An agent can only ask through GitHub, and root picks the request up by itself. This part existed before.

**🔒 What keeps it safe**

- **Enforced by the machine:** chief can't become root. Root deploys only the newest commit on `main`.
- **Only instructions and the auto mode check:** deploying only on your word, and restarting only idle servers.

## 🔴 Risks

- **Chief could deploy without your word.** The command needs a line from chief's log, but chief writes that log itself.
- **Your sessions could end by mistake.** Admin can force a restart, and only text tells it not to.
- **A reboot could bring back the old system.** If saving the boot entry fails, a retry can still say success (issue 903, open).

## ✅ Key acceptance criteria

- `success` appears only when the machine runs that commit with its settings applied.
- A normal restart never ends an open session.
- Agents get fresh settings on every deploy.

## ⚖️ Trade-offs

- Every deploy rewrites the settings all live sessions share.

## 🕳️ Known gaps

- `chief admin` has no recorded live use yet. The next deploy you ask for is its first real test.
````

## Sample: a tiny fix

````markdown
# Dates show the right year

## 🎯 What

`report` prints the right year. Before, 30 December 2024 showed as 2025.

## 🧭 Approach

The date format used `%G`, the year of the ISO week. That week already belongs to 2025. Now it uses `%Y`, the calendar year:

```diff
-date.strftime("%G-%m-%d")
+date.strftime("%Y-%m-%d")
```

`report` reads the saved date → formats it → prints `2024-12-30`.

## 🔴 Risks

None

## ✅ Key acceptance criteria

- 30 December 2024 prints as `2024-12-30`.

## ⚖️ Trade-offs

None

## 🕳️ Known gaps

None
````
