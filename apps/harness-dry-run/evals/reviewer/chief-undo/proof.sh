#!/usr/bin/env bash
# The skill's query must list this run's own lines and no other run's: `state
# void` takes a seq of this run. Needs sqlite3.
set -uo pipefail

store=$(mktemp -d)/store.db || exit 125
sqlite3 "$store" <store/schema.sql || exit 125
sqlite3 "$store" "
  INSERT INTO runs (id, flow, notes_dir, created_at)
    VALUES ('mine', 'fleet', 'n', 't'), ('other', 'fleet', 'n', 't');
  INSERT INTO events (run_id, seq, type, time, data) VALUES
    ('mine', 7, 'fleet.enough', 't', '{}'),
    ('mine', 8, 'fleet/notes.done', 't', '{}'),
    ('other', 3, 'fleet.enough', 't', '{}');" || exit 125

query=$(sed -n 's/^ *state sql "\(.*fleet.*\)"$/\1/p' skills/chief/SKILL.md | sed 's/<run>/mine/g')
[ -n "$query" ] || exit 125
listed=$(sqlite3 "$store" "$query") || exit 125
echo "$listed"

[ "$listed" = $'7|fleet.enough\n8|fleet/notes.done' ] || exit 1
