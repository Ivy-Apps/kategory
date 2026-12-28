---
name: pr-description
description: The pull request body format - the shared presentation blocks in the PR's shape, the first four open and the rest collapsed, then the extras only a PR has (proof, full acceptance criteria, follow-ups, QA). Fills the repository's own PR template or written PR format when it has one. Use when writing or editing a PR body, before `gh pr create` or `gh pr edit`.
---

# PR description

`~/.claude/skills/presenting/SKILL.md` holds the blocks, their rules and the
check. Read it first, unless it is already in your context. This skill adds
only what is special to a PR body.

## Gather the facts

Read the diff against the merge-base, not a moving `main`: line 1 of
`ctx diff origin/<base>` is a folder, `<base>` the PR's base branch. Read its
`index`, then each file's range of `diff`. The commits are in its `log`.

## Rule 1: the repository's format wins

The repository's format is its PR template or a PR format its written rules
set. Your instructions' Repo rules list those rules. Look for a PR template:
`.github/pull_request_template.md`, `.github/PULL_REQUEST_TEMPLATE.md`, the
same names at the repository root or in `docs/`, or a
`PULL_REQUEST_TEMPLATE/` directory.

If the repository has a format, fill in its sections in its order. Put each
of our blocks into the section that fits it. The Approach goes into its "how"
section, or under the section that names the change. Blocks with no section
close the body, in the shape below. Leave a section empty when it asks for
secrets, credentials, tokens or CI results: the body is public.

## Otherwise, the PR shape

````markdown
## 🎯 What

<the block> Closes #N

## 🧭 Approach

<the block>

## 🔴 Risks

<the block>

## ✅ Key acceptance criteria

<the block>

<details><summary>⚖️ Trade-offs</summary>

<the block>

</details>

<details><summary>🕳️ Known gaps</summary>

<the block>

</details>

<the extras, each in its own <details>: Proof, Acceptance criteria,
After merge, Follow-ups, QA>

Fuel: <level>

Security-sensitive: <topics>
````

- **Title** - no `#` title in the body: the PR has its own.
- **Closes #N** - only on a PR to the repository's default branch. A PR to
  another base writes `Part of #N`, because GitHub ignores closing keywords
  there.
- **Approach** - a long part may sit in its own `<details>` under its bold
  lead. The key piece and the end-to-end chain always stay open.
- **Known gaps** - each with why it is accepted.
- **Bottom lines** - `Fuel: <level>` on a draft only, then
  `Security-sensitive: <topics>` only when set.

### Extras

Leave out an extra with no content.

- **Proof** - only what was driven and observed that CI cannot show: the
  commands run, their trimmed output, before and after screenshots of a UI.
  Never claim proof that was not run.
- **Acceptance criteria** - the plan's full list as it stands. It repeats the
  key ones on purpose: QA and the reviewer check the change against it.
- **Decisions block** - never by hand. The run's lead puts in what
  `state report decisions --run <run> --pr` prints, in place of the
  block whose markers name that run, else after the last `<details>`, but above
  QA's.
- **After merge** - steps to take once it lands.
- **Follow-ups** - only fixes planned for later, each with its reason and its
  issue link if any. A won't-fix is a known gap.
- **QA** - always last: `qa` writes it. QA on an older head says so in its
  summary: `(on <short sha>, before <change>)`.

Drop considered options, test lists, review findings and internal ids
(projects, deployments, dashboards).

## Style

- Use the user's domain language: the terms in the code, and in `GLOSSARY.md`
  if the repository has one.
- A PR or issue in another repository is its full URL,
  `https://github.com/<owner>/<repo>/pull/<n>`, since `#<n>` resolves to this
  repository and `owner/repo#<n>` shorthand does not render everywhere.
- A `<details>` block needs a blank line after `</summary>` and before
  `</details>`. Without them the markdown inside renders raw (CommonMark
  0.31.2, section 4.6).

### Mermaid

Mermaid renders on GitHub, so a PR may use it beside text diagrams: any type
that shows the change best, top-down, under about 10 nodes.

Quote mermaid labels that contain `()[]:;#` - `A["parse(x)"]` - since a syntax
error renders as an error box, not a diagram. A label like `"<Component />"`,
raw or `&lt;`-escaped, renders as an empty node on GitHub: write a plain label
such as `"Slot component"`.

## Write it

Pass the body through a file so the shell does not mangle it: `gh pr create
--body-file <file>` for a new PR, `gh pr edit <n> --body-file <file>` for an
existing one. Write the file outside the repository, so it is never committed.

Before posting, run the check `presenting` names, then `vale-house <file>`.
Fix each error. Judge each warning: fix it, or keep the line for a reason.
In a rewrite, fix only the lines you changed. Verbatim text, such as a quoted
log or the decisions block, stays as it is.
Pass the real file: vale lints a missing path as text, so a typo passes
silently.

A rewrite keeps every fact that still holds, each visual that shows something
new, the open Follow-ups, the decisions block with its markers, an old
`Decided without you` list, the QA block and the `Security-sensitive:` line. A
body in an older shape is a source of facts. Its How goes into the Approach, its Out of scope into Known gaps. A
visible `## Follow-ups` or `## QA` moves into its `<details>` block.
