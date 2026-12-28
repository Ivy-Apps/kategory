#!/usr/bin/env bash
# An engineer, the child of a 10x at work, holds the ticket of issue 12. The
# skill's query must lead to the 10x: `chief open` has agent rows for root runs
# alone, so any other id reads as nobody at work. Needs sqlite3.
set -uo pipefail

store=$(mktemp -d)/store.db || exit 125
sqlite3 "$store" <store/schema.sql || exit 125
sqlite3 "$store" "
  INSERT INTO runs (id, parent_run_id, flow, notes_dir, created_at)
    VALUES ('lead', NULL, '10x-engineer', 'n', 't'), ('child', 'lead', 'engineer', 'n', 't');
  INSERT INTO events (run_id, seq, type, time, data) VALUES
    ('child', 1, 'ticket.written', 't', '{\"url\":\"https://github.com/o/r/issues/12\"}');" || exit 125

query=$(sed -n 's/^ *state sql "\(.*\)"$/\1/p' skills/chief/references/triage.md | sed 's/<n>/12/g')
[ -n "$query" ] || exit 125
named=$(sqlite3 "$store" "$query") || exit 125
[ -n "$named" ] || exit 125
agents=$(sqlite3 "$store" "SELECT id FROM runs WHERE parent_run_id IS NULL") || exit 125
echo "the query names: $named"
echo "chief open has an agent row for: $agents"

[ "${named%%|*}" = "$agents" ] || exit 1
