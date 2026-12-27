## ❓ Review incomplete

This review gives no verdict: it lacks the data one needs.

- 1 blocker or major finding went unverified, so it cannot decide the verdict.

Reviewed commit [9f8e7d6](https://github.com/o/r/commit/9f8e7d6c5b4a39281706f5e4d3c2b1a098765432)

**3 findings** · read 2 of 2 files

### Blocking (1)

- 🔴 Blocker · 🐛 Bug · Confirmed
  [The check compares the count with the wrong limit.](https://github.com/o/r/pull/1/files#diff-e5dc3bf6eb0828c0f06d81c0870634da77211acd0505554d93c3e268999e3fccR35-R37) · New
  <!-- review-location: src/limiter.ts:35-37 -->
  <!-- review:F1.blockers.1 round:1 exposure:exposed -->

<details><summary>Dropped by the verifier (3)</summary>

- **Unproven**: The window never slides. `src/limiter.ts:40`

- **Disproven**: The limit is read twice. `src/limiter.ts:42`

- **Unproven**: A blank id skips the limit. `src/limiter.ts:33`

</details>

<details><summary>Not verified, not counted (1)</summary>

- **Not verified**: Bursts pass the limit. `src/limiter.ts:44`

</details>

### Not blocking (2)

- 🟡 Minor · 🐛 Bug · Confirmed
  [A missing key shares one bucket.](https://github.com/o/r/pull/1/files#diff-e5dc3bf6eb0828c0f06d81c0870634da77211acd0505554d93c3e268999e3fccR38) · New
  <!-- review-location: src/limiter.ts:38 -->
  <!-- review:F1.regressions.4 round:1 exposure:exposed -->

- 🟡 Minor · 🔒 Security · Confirmed
  [A live API key is committed.](https://github.com/o/r/pull/1/files#diff-7859a5148ded19af212367ec9a3558864109c5515dea657bc8f11ee238765dc7R10) · New
  <!-- review-location: src/api.test.ts:10 -->
  <!-- review:F1.blockers.2 round:1 exposure:exposed -->

<details><summary>What this PR does</summary>

This PR adds rate limiting to the API.

</details>

<details><summary>Why this verdict</summary>

- No verdict: data a verdict needs is missing, as listed above. Missing data never reads as Mergeable.

- Other verdicts: Don't merge needs a proven blocker. Changes needed needs a proven major. Mergeable needs no proven blocker or major.

- Confirmed: an input traced, by reading the code, to a wrong result. Potential: the code allows an input that can reach a failure, under a stated assumption.

</details>

<details><summary>How this review ran</summary>

Round 1 · Fuel Max · 12m 34s

8 subagents: 5 reviewers · 1 skeptic · 2 verifiers

Models: 3 on claude-opus-4-5 · 4 on claude-sonnet-4-5 · 1 on the default model

Read 2 of 2 files

This round: 7 raised → 7 kept → 3 proven · 2 unproven · 1 disproven · 1 unchecked

Subagent tokens:
- 5 reviewers: 182K in (82% cached) · 9.3K out
- 1 skeptic: 30K in · 1.2K out
- 2 verifiers: 52K in (77% cached) · 2.1K out

</details>


<!-- inline comment on src/limiter.ts:35-37 -->

🔴 Blocker · 🐛 Bug · Confirmed

**The check compares the count with the wrong limit.**

**Evidence:** `free` at `src/limiter.ts:36`
The counter lives in memory.

**Fix:** Keep the counter in Redis.

<details><summary>Why this was flagged</summary>

After a deploy, every client gets a fresh quota.

</details>

<!-- review-location: src/limiter.ts:35-37 -->
<!-- review:F1.blockers.1 round:1 exposure:exposed -->


<!-- inline comment on src/limiter.ts:38 -->

🟡 Minor · 🐛 Bug · Confirmed

**A missing key shares one bucket.**

**Evidence:** `key ??` · **Assumption holds at:** `src/limiter.ts:31` → `src/limiter.ts:38`
Confirmed: a request with no key shares the bucket of every keyless request.

**Fix:** Keep the counter in Redis.

<details><summary>Why this was flagged</summary>

One client then throttles them all.

</details>

<!-- review-location: src/limiter.ts:38 -->
<!-- review:F1.regressions.4 round:1 exposure:exposed -->


<!-- inline comment on src/api.test.ts:10 -->

🟡 Minor · 🔒 Security · Confirmed

**A live API key is committed.**

**Evidence:** `sk_live`
The counter lives in memory.

**Fix:** Keep the counter in Redis.

<details><summary>Why this was flagged</summary>

After a deploy, every client gets a fresh quota.

</details>

<!-- review-location: src/api.test.ts:10 -->
<!-- review:F1.blockers.2 round:1 exposure:exposed -->
