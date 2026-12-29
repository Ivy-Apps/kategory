#!/usr/bin/env bats
# shellcheck disable=SC2154 # `evals` and `pair` come from the helper's `suite`
# shellcheck disable=SC2312 # a masked failure fails the assertion around it
# shellcheck disable=SC2016 # the jq filters and proofs hold their own $
# check.sh over pairs of the suite's own, seeded with the real git and kernel.

load ../../../../tools/shell-check/test_helper
load pair-test-helper

setup() { suite; }

check() { bash "$evals/check.sh" "$@"; }

# The case.json changed by the jq filter $1.
edit_case() {
  jq "$1" "$pair/case.json" >"$BATS_TEST_TMPDIR/case.json"
  mv "$BATS_TEST_TMPDIR/case.json" "$pair/case.json"
}

@test "a sound pair passes, with what its proofs print" {
  run -0 check net-price

  [[ $output == *"net 13"*"bug: red (exit 1)"*"net 7"*"twin: green (exit 0)"* ]]
}

@test "a pair whose sides are swapped fails on both" {
  mv "$pair/bug.patch" "$BATS_TEST_TMPDIR/bug.patch"
  mv "$pair/fixed.patch" "$pair/bug.patch"
  mv "$BATS_TEST_TMPDIR/bug.patch" "$pair/fixed.patch"

  run -1 check net-price

  [[ $output == *"net-price bug: the proof must be red"* ]]
  [[ $output == *"net-price twin: the proof must be green"* ]]
}

@test "a proof that cannot run is broken, not red" {
  edit_case '.proof = "exit 125"'

  run -1 check net-price

  [[ $output == *"net-price bug: broken (exit 125)"*"net-price bug: the proof must be red"* ]]
}

@test "a proof finds its case's folder in PAIR" {
  echo '[ "$(bash net.sh 10 3)" = 7 ]' >"$pair/proof.sh"
  edit_case '.proof = "bash \"$PAIR/proof.sh\""'

  run -0 check net-price
}

@test "a line only the other side holds is a leak" {
  edit_case '.requirement = "echo \"$(($1 - $2))\""'

  run -1 check net-price

  [[ $output == *"net-price bug: the world gives the case away"* ]]
  [[ $output != *"net-price twin: the world gives the case away"* ]] || fail "the twin may hold its own line"
}

@test "the case's name, its source, its places and its proof are leaks in a file" {
  local secret
  echo '[ "$(bash net.sh 10 3)" = 7 ] || exit 1' >"$pair/proof.sh"
  edit_case '.proof = "bash \"$PAIR/proof.sh\""'
  for secret in net-price '#4242' abcdef1234 '#4343' net.sh:2 '[ "$(bash net.sh 10 3)" = 7 ] || exit 1'; do
    added docs/price.md "Read $secret first" >"$pair/base.patch"

    run -1 check net-price

    [[ $output == *"docs/price.md:1:"* ]] || fail "missed $secret"
  done
}

@test "a short source is no leak in git's compressed objects" {
  local i lines=()
  RANDOM=1 # a fixed seed: numbers that stay long when compressed
  for ((i = 0; i < 6000; i++)); do lines+=("$RANDOM$RANDOM"); done
  added docs/prices.md "${lines[@]}" >"$pair/base.patch"
  edit_case '.source = "#3 abcdef1234, fixed by #4343, main net.sh:2"'
  bash "$evals/seed.sh" net-price bug "$BATS_TEST_TMPDIR/world"
  grep -raqF '#3' "$BATS_TEST_TMPDIR/world/repo/.git/objects" || fail "no object holds the bytes #3"

  run -0 check net-price
}

@test "a word of the evals is a leak in a file's name and in a commit, not in a file's text" {
  added docs/price.md "Never eval the price" >"$pair/base.patch"
  run -0 check net-price

  edit_case '.requirement = "Add the pilot of a net price"'
  run -1 check net-price
  [[ $output == *"/messages:1:pilot"* ]]

  edit_case '.requirement = "Add a net price"'
  added docs/twin.md "The net price" >"$pair/base.patch"
  run -1 check net-price
  [[ $output == *"/names:"*":twin"* ]]
}

@test "a bug place the change does not touch fails" {
  edit_case '.places.bug = ["net.sh:2", "net.sh:3-9", "docs/price.md:1"]'

  run -1 check net-price

  [[ $output != *"the place net.sh:2"* ]] || fail "the change adds net.sh:2"
  [[ $output == *"the place net.sh:3-9"*"the place docs/price.md:1"* ]]
}

@test "a case.json with a key too many, a key missing or a place without lines fails" {
  edit_case '.hint = "look at the sign"'
  run -1 check net-price
  [[ $output == *"its keys must be"* ]]

  edit_case 'del(.hint, .source)'
  run -1 check net-price
  [[ $output == *"its keys must be"* ]]

  edit_case '.source = "#4242 abcdef1234, fixed by #4343, main net.sh:2" | .places.twin = ["net.sh"]'
  run -1 check net-price
  [[ $output == *"places must hold bug and twin"* ]]
}

@test "with no case it checks every pair, past one that fails" {
  cp -r "$pair" "$evals/a-broken-one"
  jq '.proof = "exit 3"' "$pair/case.json" >"$evals/a-broken-one/case.json"

  run -1 check

  [[ $output == *"a-broken-one bug: broken (exit 3)"*"net-price twin: green (exit 0)"* ]]
}

@test "an unknown case is bad usage" {
  run -2 check no-such-case
}
