# Dropped event samples

The samples beside this file, `events/` and `event-cases.tsv`, are payloads as
old runs stored them. A sample is never changed or deleted: a stored row must
keep reading. For a type on main, the one way out is an entry here. It says that
the kernel no longer reads a version of an event type, and why.

`rules-check samples` reads this file. It lets the samples of a listed version
go, and refuses every other change to a sample. The entry counts only once none
of that version's samples is left, its lines in `event-cases.tsv` included.

A type that never reached main and has no row in a real store needs no entry:
its v1 may still change in place. Both exceptions are in
[ADR 0023](../../docs/adr/0023-append-only-event-store-with-rebuilt-projections.md).

An entry is a heading, `## [<type> v<N>] - YYYY-MM-DD [DROPPED]`, and below it
the reason in plain words.

- The type is matched exactly. A scoped name, such as `security/pick.final`,
  needs its own entry.
- Newest first. A version is listed once.
- Any other line that opens with two hashes fails the check.

The format is [Keep a Changelog 1.1.0](https://keepachangelog.com/en/1.1.0/),
with three differences. It lists dropped versions only, since git shows each
added sample. It has no Unreleased section, since an entry counts from its
commit. It has no groups such as Removed, since every entry is a removal.
