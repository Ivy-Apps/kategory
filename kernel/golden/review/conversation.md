## Conversation, oldest first

**@alice** (2026-01-02T03:04:05Z, comment): Why not Redis?

**@bob** (2026-01-02T03:04:35Z, review): Looks fine, one nit.

**us** (2026-01-02T03:05:06Z, comment): Memory is enough for one instance.

3 more comments not read.

2 comments not by us or an owner, member or collaborator left out.

## Thread on `src/limiter.ts:42`, resolved

**@alice** (2026-01-02T03:04:25Z): Rename it to `RateLimiter`.

**@bob** (2026-01-02T03:04:30Z): Done.

1 comment not by us or an owner, member or collaborator left out.

## 1.regressions.1 on `src/limiter.ts:42`, posted in round 1, outdated

**us** (2026-01-02T03:04:10Z): 🟠 Major · 💬 Other

**The limit resets on restart.**

The counter lives in memory.

**Fix:** Keep the counter in Redis.

<!-- review-location: src/limiter.ts:42 -->
<!-- review:1.regressions.1 round:1 -->

**@alice** (2026-01-02T03:05:35Z, hidden: resolved): It is fine for now.

2 more comments not read.

## Thread on `docs/rate limits.md`

**@carol** (2026-01-02T03:05:15Z): Document the header.

## Summary bullets not read as findings

- 🟡 Minor · The header is undocumented.

1 more review thread not read.