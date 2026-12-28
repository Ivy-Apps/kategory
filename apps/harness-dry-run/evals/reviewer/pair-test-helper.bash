# shellcheck shell=bash
# What seed.bats and check.bats share: both scripts beside a pair of the test's
# own, `net-price`, as a script finds its cases beside itself.

suite() {
  evals="$BATS_TEST_TMPDIR/suite"
  pair="$evals/net-price"
  mkdir -p "$pair"
  cp "$BATS_TEST_DIRNAME/seed.sh" "$BATS_TEST_DIRNAME/check.sh" "$evals"

  added docs/price.md 'The net price is the gross price less the discount.' >"$pair/base.patch"
  # shellcheck disable=SC2016 # the script's own arguments
  added net.sh '# net.sh <gross> <discount>' 'echo "$(($1 + $2))"' >"$pair/bug.patch"
  # shellcheck disable=SC2016 # the script's own arguments
  added net.sh '# net.sh <gross> <discount>' 'echo "$(($1 - $2))"' >"$pair/fixed.patch"
  cat >"$pair/case.json" <<'JSON'
{
  "source": "#4242 abcdef1234, fixed by #4343, main net.sh:2",
  "role": "regressions-reviewer",
  "requirement": "Add a script that prints the net price",
  "places": { "bug": ["net.sh:2"], "twin": ["net.sh:2"] },
  "proof": "net=$(bash net.sh 10 3) || exit 125; echo \"net $net\"; [ \"$net\" = 7 ]"
}
JSON
}

# A patch that adds the file $1 with the lines after it.
added() {
  local path=$1
  shift
  printf 'diff --git a/%s b/%s\nnew file mode 100644\n--- /dev/null\n+++ b/%s\n@@ -0,0 +1,%d @@\n' \
    "$path" "$path" "$path" $#
  printf '+%s\n' "$@"
}
