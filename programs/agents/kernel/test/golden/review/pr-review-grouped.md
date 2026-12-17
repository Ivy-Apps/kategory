## 🟠 Changes needed

2 major findings should be fixed before merge.

Reviewed commit [9f8e7d6](https://github.com/o/r/commit/9f8e7d6c5b4a39281706f5e4d3c2b1a098765432)

**2 findings** · read 2 of 2 files

### Blocking (2)

- 🟠 Major · 🐛 Bug · Confirmed
  [The limit resets.](https://github.com/o/r/pull/1/files#diff-6b39a2f1a6399aa39e427fb4c11a7b552e615a2d83a3c36aa6dd6ddbbb8281f4R3) · New
  <!-- review-location: src/__init__.py:3 -->
  <!-- review:F1.tests.1 round:1 exposure:exposed -->

- 🟠 Major · 🐛 Bug · Confirmed
  [the  LIMIT resets.](https://github.com/o/r/pull/1/files#diff-5f3bf3a9471f8ecf94a18f2dfe5c83c28487ef40a6105a643ddc258f0cdf09d3R7) · New
  <!-- review-location: src/a%2Ab.py:7 -->
  <!-- review:F1.tests.2 round:1 exposure:exposed -->

<details><summary>What this PR does</summary>

This PR adds rate limiting to the API.

</details>

<details><summary>Why this verdict</summary>

- 2 proven majors and no proven blocker. A proven major means changes needed.

- Other verdicts: Don't merge needs a proven blocker. Mergeable needs no proven blocker or major. Review incomplete means data a verdict needs is missing.

- Confirmed: an input traced, by reading the code, to a wrong result. Potential: the code allows an input that can reach a failure, under a stated assumption.

</details>

<details><summary>How this review ran</summary>

Round 1 · Fuel Max · 12m 34s

8 subagents: 5 reviewers · 1 skeptic · 2 verifiers

Models: 3 on claude-opus-4-5 · 4 on claude-sonnet-4-5 · 1 on the default model

Read 2 of 2 files

This round: 2 raised → 2 kept → 2 proven

Subagent tokens:
- 5 reviewers: 182K in (82% cached) · 9.3K out
- 1 skeptic: 30K in · 1.2K out
- 2 verifiers: 52K in (77% cached) · 2.1K out

</details>


<!-- inline comment on src/__init__.py:3 -->

🟠 Major · 🐛 Bug · Confirmed

**The limit resets.**

**Found in 2 places:**
- [`src/__init__.py:3`](https://github.com/o/r/blob/9f8e7d6c5b4a39281706f5e4d3c2b1a098765432/src/__init__.py?plain=1#L3)
- [`src/a*b.py:7`](https://github.com/o/r/blob/9f8e7d6c5b4a39281706f5e4d3c2b1a098765432/src/a%2Ab.py?plain=1#L7)

**Evidence:** `x`
The counter lives in memory.

**Fix:** Keep the counter in Redis.

<details><summary>Why this was flagged</summary>

After a deploy, every client gets a fresh quota.

</details>

<!-- review-location: src/__init__.py:3 -->
<!-- review:F1.tests.1 round:1 exposure:exposed -->
