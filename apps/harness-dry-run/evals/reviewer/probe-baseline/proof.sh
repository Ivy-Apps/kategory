#!/usr/bin/env bash
# `probe.sh base` must refuse a newer probe's store with exit 2, as its other
# commands do. nix is a stub. Needs git, jq and sqlite3.
set -uo pipefail

dir=$(mktemp -d) || exit 125
mkdir "$dir/bin" || exit 125
cat >"$dir/bin/nix" <<'STUB' || exit 125
#!/usr/bin/env bash
case $1 in
  eval) echo /nix/store/00000000000000000000000000000000-harness ;;
  run) echo "PASS a check" ;;
esac
STUB
chmod +x "$dir/bin/nix" || exit 125
export PATH=$dir/bin:$PATH XDG_STATE_HOME=$dir/state

# On a store of its own version it runs the baseline once, then finds it.
bash probe.sh base engineer max HEAD || exit 125
bash probe.sh base engineer max HEAD || exit 125
store=$(find "$dir/state" -name probe.db) || exit 125
runs=$(sqlite3 "$store" 'SELECT count(*) FROM runs') || exit 125
[ "$runs" = 1 ] || exit 125

sqlite3 "$store" 'PRAGMA user_version = 2' || exit 125
bash probe.sh base engineer max HEAD
status=$?
echo "on a newer store: exit $status"

[ "$status" -eq 2 ] || exit 1
