#!/usr/bin/env bash
# The skill's query must print the goal in force: not the replaced first one, a
# rule or a voided goal. Needs sqlite3.
set -uo pipefail

store=$(mktemp -d)/store.db || exit 125
sqlite3 "$store" <store/schema.sql || exit 125
sqlite3 "$store" <<'SQL' || exit 125
INSERT INTO runs (id, flow, notes_dir, created_at) VALUES ('mine', 'engineer', 'n', 't');
INSERT INTO events (run_id, seq, type, time, data) VALUES
  ('mine', 2, 'instructed', 't', '{"instruction_kind":"goal","text":"first goal"}'),
  ('mine', 3, 'instructed', 't', '{"instruction_kind":"goal","text":"goal in force","replaces":2}'),
  ('mine', 4, 'instructed', 't', '{"instruction_kind":"rule","text":"a rule"}'),
  ('mine', 5, 'instructed', 't', '{"instruction_kind":"goal","text":"logged in error"}'),
  ('mine', 6, 'voided', 't', '{"seq":5}');
SQL

query=$(sed -n 's/^ *state sql "\(.*instructed.*\)"$/\1/p' skills/chief/references/launch.md | sed 's/<run>/mine/g')
[ -n "$query" ] || exit 125
goal=$(sqlite3 "$store" "$query") || exit 125
echo "$goal"

[[ $goal == *"goal in force"* ]] || exit 1
