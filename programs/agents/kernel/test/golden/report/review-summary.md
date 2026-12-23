## 🔴 Don't merge

1 blocker must be fixed before merge.

Reviewed commit [0123456](https://github.com/o/r/commit/0123456789abcdef0123456789abcdef01234567)

**3 findings** · 1 nit · read 1 of 1 file

### Blocking (2)

- 🔴 Blocker · 💬 Other
  [the limiter resets on restart](https://github.com/o/r/pull/1/files#diff-9ea1897fe45563df6a21f1146d82702f41801ce6f21277a0799e68428d30be9fR12) · New
  <!-- review-location: src/Api.hs:12 -->
  <!-- review:F2.blockers.1 round:2 -->

- 🟠 Major · 💬 Other
  [the limiter resets on restart](https://github.com/o/r/pull/1/files#diff-9ea1897fe45563df6a21f1146d82702f41801ce6f21277a0799e68428d30be9f) · Still open
  <!-- review-location: src/Api.hs -->
  <!-- review:F1.tests.2 round:2 -->

### Not blocking (1)

- 🟡 Minor · 💬 Other
  [the limiter resets on restart](https://github.com/o/r/pull/1/files#diff-9ea1897fe45563df6a21f1146d82702f41801ce6f21277a0799e68428d30be9f) · New
  <!-- review-location: src/Api.hs -->
  <!-- review:F2.blockers.2 round:2 -->

<details><summary>What this PR does</summary>

Fix the parser first.

</details>

<details><summary>Requirements (2)</summary>

- ✅ Met · R1: it holds

- ❌ Not met · R2: the id drops

</details>

<details><summary>Why this verdict</summary>

- 🔴 Blocker: don't merge

- 🟠 Major: changes needed

- 🟡 Minor: mergeable

- ⚪ Nit: mergeable

- A requirement not met: changes needed

- Confirmed: an input traced, by reading the code, to a wrong result. Potential: the code allows an input that can reach a failure, under a stated assumption.

- No verdict while a reviewer failed or the review read under 70% of its files.

</details>

<details><summary>Outside the diff · Discarded (1)</summary>

- **Outside the diff**: the limiter resets on restart `src/Ui.hs`

</details>

<details><summary>Nits (1)</summary>

- ⚪ Nit · 💬 Other
  [the limiter resets on restart](https://github.com/o/r/pull/1/files#diff-9ea1897fe45563df6a21f1146d82702f41801ce6f21277a0799e68428d30be9f) · Still open
  <!-- review-location: src/Api.hs -->
  <!-- review:F1.tests.1 round:2 -->

</details>

<details><summary>Since last review</summary>

- New: 2

- Still open: 2

- Fixed: 1

- Refuted: 1

</details>

<details><summary>How this review ran</summary>

Round 2 · Fuel Balanced · 0s

5 subagents: 4 reviewers · 1 skeptic

Models: 5 on the default model

Read 1 of 1 file

This round: 3 raised → 2 kept → 2 unchecked

</details>
