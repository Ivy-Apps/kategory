#!/usr/bin/env bats
# shellcheck disable=SC2312 # a masked failure fails the assertion around it

load ../../tools/shell-check/test_helper

setup() {
  export XDG_STATE_HOME="$BATS_TEST_TMPDIR/state"
  export TMPDIR="$BATS_TEST_TMPDIR/tmp"
  mkdir -p "$TMPDIR"
  # shellcheck source=apps/harness-dry-run/probe-store.sh
  source "$BATS_TEST_DIRNAME/probe-store.sh"

  db="$BATS_TEST_TMPDIR/probe.db"
  key="$BATS_TEST_TMPDIR/key.json"
  key_for "$(printf 'a%.0s' {1..64})" >"$key"
  # The branch's key: another tree.
  branch_key="$BATS_TEST_TMPDIR/branch-key.json"
  key_for "$(printf 'b%.0s' {1..64})" >"$branch_key"
}

# A key with the tree $1.
key_for() {
  jq -n --arg tree "$1" '{flow: "happy", fuel: "Max",
    harness: "/nix/store/0123456789abcdfghijklmnpqrsvwxyz-claude-kategory", tree: $tree}'
}

# A one-run export document under the key file $1: run id $2, then pairs of
# pass|fail and a check id.
doc() {
  local key_file=$1 run=$2
  shift 2
  jq -n --slurpfile key "$key_file" --arg run "$run" '$key[0] + {version: 1, runs: [{
    runId: $run, rev: "0123456789abcdef0123456789abcdef01234567",
    results: [$ARGS.positional as $p | range(0; $p | length; 2) | {check: $p[. + 1], passed: ($p[.] == "pass")}]
  }]}' --args "$@"
}

# Stores one run under the key file $2 in the store $1, as doc takes the rest.
store() {
  local store_db=$1 key_file=$2 run=$3
  shift 3
  doc "$key_file" "$run" "$@" >"$BATS_TEST_TMPDIR/$run.json"
  probe_import "$store_db" "$BATS_TEST_TMPDIR/$run.json"
}

rows() { sqlite3 "$db" 'SELECT count(*) FROM runs; SELECT count(*) FROM results;' | paste -sd ' '; }

# --- parse

@test "parse keeps PASS and FAIL lines as checks and skips ERROR and every other line" {
  run --separate-stderr probe_parse <<'EOF'
INFO run dir /tmp/x
PASS lead recorded a plan
FAIL review found no blocker
ERROR case 3 expected ask got nothing
first: 3 cases, 1 PASS, 1 FAIL, 1 ERROR
PASSED not a verdict
EOF

  [ "$status" -eq 0 ]
  [ "$(jq -c . <<<"$output")" = '[{"check":"lead recorded a plan","passed":true},{"check":"review found no blocker","passed":false}]' ]
}

@test "parse cuts a first case at its first ' expected ', even when the got text holds another" {
  run --separate-stderr probe_parse <<'EOF'
PASS engineer: fix the bug expected state next got state next expected nothing
FAIL architect: plan expected ask | plan got the turn expected ask
EOF

  [ "$status" -eq 0 ]
  [ "$(jq -c 'map(.check)' <<<"$output")" = '["engineer: fix the bug","architect: plan"]' ]
}

@test "parse refuses a run that names one check twice, naming it, with exit 3" {
  run --separate-stderr probe_parse <<'EOF'
PASS one
FAIL two
PASS two expected x got y
EOF

  [ "$status" -eq 3 ]
  [ -z "$output" ]
  [[ $stderr == *two* ]]
}

@test "parse refuses a run with no check line with exit 3" {
  run --separate-stderr probe_parse <<<$'ERROR only\nINFO nothing'

  [ "$status" -eq 3 ]
  [ -z "$output" ]
}

# --- schema

@test "an empty store gets the schema at user_version 1, tagged as the probe's" {
  probe_db_open "$db"

  [ "$(sqlite3 "$db" 'PRAGMA user_version; PRAGMA application_id;' | paste -sd ' ')" = "1 $probe_application_id" ]
  [ "$(rows)" = "0 0" ]
}

@test "a store at user_version 1 is used as it stands" {
  store "$db" "$key" run1 pass a

  probe_db_open "$db"

  [ "$(rows)" = "1 1" ]
}

@test "a store at a newer user_version, or another program's file, is refused with exit 2 and left as it was" {
  local tag
  for tag in "user_version = 2" "application_id = 42"; do
    rm -f "$db"
    probe_db_open "$db"
    sqlite3 "$db" "PRAGMA $tag;"
    cp "$db" "$BATS_TEST_TMPDIR/before.db"

    run --separate-stderr probe_db_open "$db"

    [ "$status" -eq 2 ] || fail "$tag: status $status"
    [[ $stderr == *"$db"* ]]
    cmp "$db" "$BATS_TEST_TMPDIR/before.db"
  done
}

@test "the schema refuses a missing field, a passed outside 0 and 1, and a result of an unknown run" {
  probe_db_open "$db"
  local bad
  for bad in \
    "INSERT INTO runs (run_id, flow, fuel, harness, tree) VALUES ('r', 'f', 'u', 'h', 't');" \
    "INSERT INTO runs VALUES ('r', NULL, 'u', 'h', 't', 'v');" \
    "INSERT INTO runs VALUES ('r', 'f', 'u', 'h', 't', 'v'); INSERT INTO results VALUES ('r', 'c', 2);" \
    "INSERT INTO runs VALUES ('r', 'f', 'u', 'h', 't', 'v'); INSERT INTO results VALUES ('r', NULL, 1);" \
    "INSERT INTO results VALUES ('unknown', 'c', 1);"; do
    run probe_query "$db" '{}' <<<"$bad"

    [ "$status" -ne 0 ] || fail "accepted: $bad"
    sqlite3 "$db" 'DELETE FROM results; DELETE FROM runs;'
  done
}

# --- import

@test "bad documents are refused with exit 2 before the store is touched" {
  local good bad
  good=$(doc "$key" run1 pass a)
  for bad in \
    'not json' \
    '' \
    "$good $good" \
    "$(jq '.version = 2' <<<"$good")" \
    "$(jq '.version = "1"' <<<"$good")" \
    "$(jq 'del(.flow)' <<<"$good")" \
    "$(jq '.fuel = ""' <<<"$good")" \
    "$(jq '.harness = "/tmp/claude-kategory"' <<<"$good")" \
    "$(jq '.tree = "A"' <<<"$good")" \
    "$(jq '.runs = []' <<<"$good")" \
    "$(jq '.runs = [1]' <<<"$good")" \
    "$(jq '.runs[0].rev = "main"' <<<"$good")" \
    "$(jq 'del(.runs[0].runId)' <<<"$good")" \
    "$(jq '.runs[0].results = []' <<<"$good")" \
    "$(jq '.runs[0].results[0].passed = "yes"' <<<"$good")" \
    "$(jq '.runs[0].results[0].check = "two\nlines"' <<<"$good")" \
    "$(jq '.runs[0].results += .runs[0].results' <<<"$good")" \
    "$(jq '.runs += .runs' <<<"$good")"; do
    printf '%s' "$bad" >"$BATS_TEST_TMPDIR/bad.json"

    run --separate-stderr probe_import "$db" "$BATS_TEST_TMPDIR/bad.json"

    [ "$status" -eq 2 ] || fail "status $status for: $bad"
    [ ! -e "$db" ] || fail "store touched by: $bad"
  done
}

@test "a check id with a quote, a tab and unicode comes back byte for byte" {
  local id=$'it\'s "quoted"\tthen tabbed: café ✓'
  store "$db" "$key" run1 fail "$id"
  store "$db" "$branch_key" branch fail "$id"

  run --separate-stderr probe_export "$db" "$key"
  [ "$status" -eq 0 ]
  [ "$(jq -r '.runs[0].results[0].check' <<<"$output")" = "$id" ]

  run --separate-stderr probe_diff "$db" "$key" branch
  [ "${lines[0]}" = "known failure"$'\t'"$id"$'\t'"base 0/1" ]
}

@test "an import that fails part way stores nothing and exits 4" {
  probe_db_open "$db"
  sqlite3 "$db" "CREATE TRIGGER boom BEFORE INSERT ON results BEGIN SELECT RAISE(ABORT, 'boom'); END;"
  doc "$key" run1 pass a >"$BATS_TEST_TMPDIR/run1.json"

  run --separate-stderr probe_import "$db" "$BATS_TEST_TMPDIR/run1.json"

  # A store failure is 4, never the 1 of a new failure.
  [ "$status" -eq 4 ]
  [ "$(rows)" = "0 0" ]
}

@test "B9: importing a document twice stores what importing it once does, and says the runs were kept" {
  local once
  store "$db" "$key" run1 pass a fail b
  once=$(probe_export "$db" "$key")

  run --separate-stderr probe_import "$db" "$BATS_TEST_TMPDIR/run1.json"

  [ "$status" -eq 0 ]
  [[ $stderr == *"1 run already stored"* ]]
  [ "$(probe_export "$db" "$key")" = "$once" ]
}

@test "a stored run is never changed: a document claiming other results for its id adds nothing to it" {
  store "$db" "$key" run1 pass a
  doc "$key" run1 fail a fail extra >"$BATS_TEST_TMPDIR/other.json"

  probe_import "$db" "$BATS_TEST_TMPDIR/other.json"

  [ "$(probe_export "$db" "$key" | jq -c '.runs[0].results')" = '[{"check":"a","passed":true}]' ]
}

# --- counts, verdicts and export

@test "count runs counts only the runs stored under the key" {
  [ "$(probe_count_runs "$db" "$key")" = 0 ]
  store "$db" "$key" run1 pass a
  store "$db" "$key" run2 fail a
  store "$db" "$branch_key" branch pass a

  [ "$(probe_count_runs "$db" "$key")" = 2 ]
  [ "$(probe_count_runs "$db" "$branch_key")" = 1 ]
}

@test "B4: per-check counts are the sum over runs, whatever order the runs are stored in" {
  local order n expected
  expected=$'pass\ta\tbase 2/3\npass\tb\tbase 1/1\npass\tc\tbase 0/2'
  for order in "1 2 3" "3 2 1" "2 3 1"; do
    rm -f "$db"
    store "$db" "$branch_key" branch pass a pass b pass c
    for n in $order; do
      case $n in
        1) store "$db" "$key" run1 pass a fail c ;;
        2) store "$db" "$key" run2 pass a pass b ;;
        3) store "$db" "$key" run3 fail a fail c ;;
        *) return 1 ;;
      esac
    done

    run --separate-stderr probe_diff "$db" "$key" branch

    [ "$(head -n 3 <<<"$output")" = "$expected" ] || fail "order $order: $output"
  done
}

@test "B5: two writers at once both land" {
  local round a
  for round in 1 2 3 4 5; do
    rm -f "$db"
    doc "$key" "a$round" pass x >"$BATS_TEST_TMPDIR/a.json"
    doc "$key" "b$round" fail x >"$BATS_TEST_TMPDIR/b.json"

    probe_import "$db" "$BATS_TEST_TMPDIR/a.json" &
    a=$!
    probe_import "$db" "$BATS_TEST_TMPDIR/b.json" &
    wait "$a" "$!"

    [ "$(probe_count_runs "$db" "$key")" = 2 ] || fail "round $round"
  done
}

@test "B6: one verdict per check from the base's runs, and only a new failure exits 1" {
  store "$db" "$key" base1 pass always-passes pass flaky fail always-fails pass not-run
  store "$db" "$key" base2 pass always-passes fail flaky fail always-fails
  store "$db" "$branch_key" branch fail always-passes fail flaky fail always-fails fail new-check pass passes

  run --separate-stderr probe_diff "$db" "$key" branch

  [ "$status" -eq 1 ]
  [ "$output" = "$(printf '%s\t%s\t%s\n' \
    'known failure' always-fails 'base 0/2' \
    'new failure' always-passes 'base 2/2' \
    'known flaky' flaky 'base 1/2' \
    'no baseline' new-check 'base 0/0' \
    'not run' not-run 'base 1/1' \
    'pass' passes 'base 0/0')"$'\n'"probe: 1 new failures" ]
}

@test "B6: a branch with no new failure exits 0" {
  store "$db" "$key" base1 pass a fail b
  store "$db" "$branch_key" branch pass a fail b

  run --separate-stderr probe_diff "$db" "$key" branch

  [ "$status" -eq 0 ]
  [ "${lines[-1]}" = "probe: 0 new failures" ]
}

@test "the diff leaves the branch's own run out of the base when the two keys are equal" {
  store "$db" "$key" base1 pass a
  store "$db" "$key" branch fail a

  run --separate-stderr probe_diff "$db" "$key" branch

  [ "$status" -eq 1 ]
  [ "${lines[0]}" = $'new failure\ta\tbase 1/1' ]
}

@test "B7: the diff is sorted by check id in byte order and the same whatever order runs were stored in" {
  local first second
  store "$db" "$branch_key" branch pass b fail B pass $'é' pass a
  store "$db" "$key" base1 pass b pass B
  store "$db" "$key" base2 fail a pass $'é'
  first=$(probe_diff "$db" "$key" branch || true)
  rm -f "$db"
  store "$db" "$key" base2 fail a pass $'é'
  store "$db" "$key" base1 pass b pass B
  store "$db" "$branch_key" branch pass a pass $'é' fail B pass b

  second=$(probe_diff "$db" "$key" branch || true)

  [ "$first" = "$second" ]
  [ "$(cut -f 2 <<<"$first" | head -n 4 | paste -sd ' ')" = "B a b "$'é' ]
}

@test "B8 and merge laws: export then import reproduces the store, in any order, and the empty store adds nothing" {
  local case
  for case in single several unicode; do
    rm -f "$db" "$BATS_TEST_TMPDIR/a.db" "$BATS_TEST_TMPDIR/b.db"
    case $case in
      single) store "$db" "$key" run1 pass a ;;
      several)
        store "$db" "$key" run1 pass a fail b
        store "$db" "$key" run2 fail a
        store "$db" "$key" run3 pass c pass a
        ;;
      unicode)
        store "$db" "$key" $'rün' pass $'✓ "q"\tt'
        store "$db" "$key" run2 fail $'✓ "q"\tt'
        ;;
      *) return 1 ;;
    esac
    probe_export "$db" "$key" >"$BATS_TEST_TMPDIR/all.json"
    # Two documents splitting the runs; a single run is in both.
    jq '.runs |= if length > 1 then .[:-1] else . end' "$BATS_TEST_TMPDIR/all.json" >"$BATS_TEST_TMPDIR/head.json"
    jq '.runs |= .[-1:]' "$BATS_TEST_TMPDIR/all.json" >"$BATS_TEST_TMPDIR/tail.json"

    probe_import "$BATS_TEST_TMPDIR/a.db" "$BATS_TEST_TMPDIR/head.json"
    probe_import "$BATS_TEST_TMPDIR/a.db" "$BATS_TEST_TMPDIR/tail.json"
    probe_import "$BATS_TEST_TMPDIR/b.db" "$BATS_TEST_TMPDIR/tail.json"
    probe_import "$BATS_TEST_TMPDIR/b.db" "$BATS_TEST_TMPDIR/head.json"

    [ "$(probe_export "$BATS_TEST_TMPDIR/a.db" "$key")" = "$(cat "$BATS_TEST_TMPDIR/all.json")" ] || fail "$case: head then tail"
    [ "$(probe_export "$BATS_TEST_TMPDIR/b.db" "$key")" = "$(cat "$BATS_TEST_TMPDIR/all.json")" ] || fail "$case: tail then head"
  done
}

@test "export prints the key's runs as versioned JSON, sorted by run id then check, with a trailing newline" {
  store "$db" "$key" run2 fail b pass a
  store "$db" "$key" run1 pass a
  store "$db" "$branch_key" branch pass a

  probe_export "$db" "$key" >"$BATS_TEST_TMPDIR/export.json"

  [ "$(jq -c '{version, flow, fuel, harness, tree}' "$BATS_TEST_TMPDIR/export.json")" = "$(jq -c '{version: 1} + .' "$key")" ]
  [ "$(jq -c '[.runs[] | [.runId, (.results[] | [.check, .passed])]]' "$BATS_TEST_TMPDIR/export.json")" = '[["run1",["a",true]],["run2",["a",true],["b",false]]]' ]
  [ "$(tail -c 1 "$BATS_TEST_TMPDIR/export.json" | od -An -c | tr -d ' ')" = '\n' ]
  [ "$(sed -n 2p "$BATS_TEST_TMPDIR/export.json")" = '  "version": 1,' ]
}

@test "export of a key with no stored run is refused with exit 2" {
  store "$db" "$branch_key" branch pass a

  run --separate-stderr probe_export "$db" "$key"

  [ "$status" -eq 2 ]
  [ -z "$output" ]
}
