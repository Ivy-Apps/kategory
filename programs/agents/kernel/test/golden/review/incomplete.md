## ❓ Review incomplete

This review gives no verdict: it lacks the data one needs.

- The review skipped its plan step.
- 2 reviewers failed, so their files stay unread.
- 1 reviewer never handed back.
- Read 2 of 5 files to review: a verdict needs 70%.

Reviewed commit [9f8e7d6](https://github.com/o/r/commit/9f8e7d6c5b4a39281706f5e4d3c2b1a098765432)

**1 finding** · read 2 of 5 files

### Blocking (1)

- 🟠 Major · 💬 Other
  [The limit resets when the server restarts.](https://github.com/o/r/pull/1/files#diff-e5dc3bf6eb0828c0f06d81c0870634da77211acd0505554d93c3e268999e3fccR42) · New
  <!-- review-location: src/limiter.ts:42 -->
  <!-- review:F1.regressions.1 round:1 -->

<details><summary>Files not read (3)</summary>

- `docs/guide.md`

- `src/server.ts`

- `src/store.ts`

</details>

<details><summary>What this PR does</summary>

The limiter resets on restart; the review read too little.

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

<details><summary>How this review ran</summary>

Round 1 · Fuel Max · 12m 34s

5 reviewers: 2 on claude-opus-4-5 · 2 on claude-sonnet-4-5 · 1 on the default model

Reviewer tokens: 182400 in (150000 cached) · 9310 out (incl. reasoning)

Skeptic tokens: 30000 in · 1200 out (incl. reasoning)

Verifier tokens: 52000 in (40000 cached) · 2100 out (incl. reasoning)

</details>


<!-- inline comment on src/limiter.ts:42 -->

🟠 Major · 💬 Other

**The limit resets when the server restarts.**

The counter lives in memory.

**Fix:** Keep the counter in Redis.

<details><summary>Why this was flagged</summary>

After a deploy, every client gets a fresh quota.

</details>

<!-- review-location: src/limiter.ts:42 -->
<!-- review:F1.regressions.1 round:1 -->
