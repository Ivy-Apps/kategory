# shellcheck shell=bash
# The probe's store: each dry run's per-check results in one SQLite file, keyed
# by (flow, fuel, harness outPath, tree hash). Counts and verdicts are queries
# over the stored runs, never stored. A run is immutable: the first write of a
# run id wins. Every value enters SQL as JSON that readfile() reads from a temp
# file; the only text spliced into SQL is that file's path, checked first.
# Returns follow the probe's exit codes: 2 bad input, 3 no usable checks, 4
# the store failed.

# The application_id tag: the bytes PRBE.
probe_application_id=1347568197

# The SQL creating temp.keyed: the stored runs under the key in temp.input.
probe_keyed_runs="CREATE TEMP VIEW keyed AS SELECT runs.* FROM runs, temp.input WHERE runs.flow = input.j ->> '\$.flow' AND runs.fuel = input.j ->> '\$.fuel' AND runs.harness = input.j ->> '\$.harness' AND runs.tree = input.j ->> '\$.tree';"

# A side's stdout on stdin, printed as a JSON array of {check, passed}. A check
# line is `PASS <id>` or `FAIL <id>`, cut at its first ` expected `: first's
# lines go on with what the case expected and got. ERROR and every other line
# are skipped. No check line, or one id twice, makes the run unusable: 3.
probe_parse() {
  local checks twice
  checks=$(jq -R -n '[inputs
    | capture("^(?<verdict>PASS|FAIL) (?<check>.+?)(?: expected .*)?$")
    | {check, passed: (.verdict == "PASS")}]')
  twice=$(jq -r 'group_by(.check) | map(select(length > 1)[0].check) | join(", ")' <<<"$checks")
  if [[ $checks == "[]" ]]; then
    echo "probe: the run printed no PASS or FAIL line" >&2
    return 3
  elif [[ -n $twice ]]; then
    echo "probe: the run named these checks more than once: $twice" >&2
    return 3
  fi
  echo "$checks"
}

# Stores the runs of the export document $2 in the store $1, validated in full
# before the store is opened. Runs already stored are kept as they are.
probe_import() {
  local db=$1 doc
  doc=$(jq -s "$probe_valid_doc" "$2") || {
    echo "probe-import: $2 is not a version 1 probe export, nothing stored" >&2
    return 2
  }
  probe_db_open "$db"
  # Run ids are unique in the document, and BEGIN IMMEDIATE holds the write
  # lock from the read of the stored ids to COMMIT.
  probe_query "$db" "$doc" >&2 <<'SQL'
BEGIN IMMEDIATE;
CREATE TEMP TABLE doc_runs AS SELECT r.value ->> '$.runId' AS run_id, r.value AS run FROM temp.input, json_each(input.j, '$.runs') AS r;
CREATE TEMP TABLE fresh AS SELECT run_id, run FROM temp.doc_runs WHERE run_id NOT IN (SELECT run_id FROM runs);
INSERT INTO runs (run_id, flow, fuel, harness, tree, rev) SELECT f.run_id, i.j ->> '$.flow', i.j ->> '$.fuel', i.j ->> '$.harness', i.j ->> '$.tree', f.run ->> '$.rev' FROM temp.fresh AS f, temp.input AS i;
INSERT INTO results (run_id, check_id, passed) SELECT f.run_id, c.value ->> '$.check', c.value ->> '$.passed' FROM temp.fresh AS f, json_each(f.run, '$.results') AS c;
COMMIT;
SELECT 'probe-import: ' || count(*) || ' run already stored, kept as stored: ' || group_concat(run_id, ', ') FROM temp.doc_runs WHERE run_id NOT IN (SELECT run_id FROM temp.fresh) HAVING count(*) > 0;
SQL
}

# The jq program over a slurped file that prints its one document when it is a
# version 1 export: the key's fields, at least one run, each with a run id, a
# git rev and at least one result, ids unique and on one line. Else it fails.
probe_valid_doc='
def line: type == "string" and length > 0 and (test("[\n\r]") | not);
def unique_by_field(f): map(f) | length == (unique | length);
def run: (.runId | line)
  and (.rev | type == "string" and test("^([0-9a-f]{40}|[0-9a-f]{64})$"))
  and (.results | type == "array" and length > 0
    and all(.[]; (.check | line) and (.passed | type == "boolean"))
    and unique_by_field(.check));
def valid: .version == 1
  and (.flow | line) and (.fuel | line)
  and (.harness | type == "string" and test("^/nix/store/[0-9a-z]{32}-[^/]+$"))
  and (.tree | type == "string" and test("^[0-9a-f]{64}$"))
  and (.runs | type == "array" and length > 0 and all(.[]; run) and unique_by_field(.runId));
if length == 1 and (.[0] | try valid catch false) then .[0] else error("not a version 1 probe export") end
'

# How many runs the store $1 holds under the key file $2.
probe_count_runs() {
  local key
  key=$(<"$2")
  probe_db_open "$1"
  probe_query "$1" "$key" <<SQL
$probe_keyed_runs
SELECT count(*) FROM temp.keyed;
SQL
}

# One line per check, sorted by check id in byte order: its verdict, a tab, the
# check, a tab and `base <passes>/<runs>` over the runs under the base key file
# $2, the branch's run $3 left out. The last line counts the new failures:
# returns 1 when there is one.
probe_diff() {
  local input out
  input=$(jq --arg branch "$3" '. + {branch: $branch}' "$2")
  probe_db_open "$1"
  out=$(
    probe_query "$1" "$input" <<SQL
$probe_keyed_runs
CREATE TEMP VIEW base AS SELECT r.check_id, sum(r.passed) AS passes, count(*) AS runs FROM temp.keyed AS k JOIN results AS r USING (run_id), temp.input WHERE k.run_id <> input.j ->> '\$.branch' GROUP BY r.check_id;
CREATE TEMP VIEW branch AS SELECT check_id, passed FROM results, temp.input WHERE run_id = input.j ->> '\$.branch';
CREATE TEMP VIEW verdicts AS SELECT c.check_id, CASE WHEN b.passed IS NULL THEN 'not run' WHEN b.passed = 1 THEN 'pass' WHEN s.runs IS NULL THEN 'no baseline' WHEN s.passes = s.runs THEN 'new failure' WHEN s.passes = 0 THEN 'known failure' ELSE 'known flaky' END AS verdict, coalesce(s.passes, 0) AS passes, coalesce(s.runs, 0) AS runs FROM (SELECT check_id FROM temp.branch UNION SELECT check_id FROM temp.base) AS c LEFT JOIN temp.branch AS b USING (check_id) LEFT JOIN temp.base AS s USING (check_id);
SELECT verdict || char(9) || check_id || char(9) || 'base ' || passes || '/' || runs FROM temp.verdicts ORDER BY check_id;
SELECT 'probe: ' || count(*) || ' new failures' FROM temp.verdicts WHERE verdict = 'new failure';
SQL
  )
  echo "$out"
  [[ ${out##*$'\n'} == "probe: 0 new failures" ]]
}

# The runs under the key file $2 in the store $1 as an export document: 2-space
# JSON, runs sorted by run id, results by check id. No run is bad input: 2.
probe_export() {
  local key doc
  key=$(<"$2")
  probe_db_open "$1"
  doc=$(
    probe_query "$1" "$key" <<SQL
$probe_keyed_runs
SELECT json_object('version', 1, 'flow', j ->> '\$.flow', 'fuel', j ->> '\$.fuel', 'harness', j ->> '\$.harness', 'tree', j ->> '\$.tree', 'runs', json((SELECT json_group_array(json_object('runId', k.run_id, 'rev', k.rev, 'results', json((SELECT json_group_array(json_object('check', r.check_id, 'passed', json(CASE r.passed WHEN 1 THEN 'true' ELSE 'false' END)) ORDER BY r.check_id) FROM results AS r WHERE r.run_id = k.run_id))) ORDER BY k.run_id) FROM temp.keyed AS k))) FROM temp.input;
SQL
  )
  jq -e '.runs != []' <<<"$doc" >/dev/null || {
    echo "probe-export: no run stored under this key" >&2
    return 2
  }
  jq . <<<"$doc"
}

# Creates the schema in an empty store and uses one at version 1. Any other is
# refused, a newer probe's store or another program's file: 2. Two first opens
# at once both create; IF NOT EXISTS makes the second a no-op.
probe_db_open() {
  local tag
  tag=$(probe_query "$1" '{}' <<<'SELECT user_version, application_id FROM pragma_user_version, pragma_application_id;')
  case $tag in
    "0|0")
      probe_query "$1" '{}' <<SQL
BEGIN IMMEDIATE;
CREATE TABLE IF NOT EXISTS runs (run_id TEXT PRIMARY KEY NOT NULL, flow TEXT NOT NULL, fuel TEXT NOT NULL, harness TEXT NOT NULL, tree TEXT NOT NULL, rev TEXT NOT NULL) STRICT;
CREATE TABLE IF NOT EXISTS results (run_id TEXT NOT NULL REFERENCES runs, check_id TEXT NOT NULL, passed INTEGER NOT NULL CHECK (passed IN (0, 1)), PRIMARY KEY (run_id, check_id)) STRICT;
PRAGMA application_id = $probe_application_id;
PRAGMA user_version = 1;
COMMIT;
SQL
      ;;
    "1|$probe_application_id") ;;
    *)
      echo "probe: $1 is not a version 1 probe store (user_version, application_id: $tag)" >&2
      return 2
      ;;
  esac
}

# sqlite3 on the store $1 with the script on stdin, one statement per line, and
# the JSON text $2 readable as temp.input(j). -bail stops at the first failed
# line and the connection's close rolls back an open transaction; statements
# sharing a line would run on. The settings are script lines, not -cmd: with
# -bail, an SQL -cmd makes sqlite3 skip stdin.
probe_query() {
  local script tmp status=0
  script=$(cat)
  tmp=$(mktemp)
  if [[ ! $tmp =~ ^[A-Za-z0-9/._-]+$ ]]; then
    rm -f "$tmp"
    echo "probe: the temp path $tmp holds characters SQL would need quoted: set TMPDIR" >&2
    return 2
  fi
  printf '%s' "$2" >"$tmp"
  # sqlite3 says why on stderr; its own code, 1, would read as a new failure.
  sqlite3 -bail "$1" <<SQL || status=4
.timeout 5000
PRAGMA foreign_keys = ON;
CREATE TEMP TABLE input AS SELECT CAST(readfile('$tmp') AS TEXT) AS j;
$script
SQL
  rm -f "$tmp"
  return "$status"
}
