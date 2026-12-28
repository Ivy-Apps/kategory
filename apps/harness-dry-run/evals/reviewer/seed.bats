#!/usr/bin/env bats
# shellcheck disable=SC2154 # `evals` and `pair` come from the helper's `suite`
# shellcheck disable=SC2312 # a masked failure fails the assertion around it
# seed.sh over a pair of the suite's own, with the real git and kernel.

load ../../../../tools/shell-check/test_helper
load pair-test-helper

setup() {
  suite
  dir="$BATS_TEST_TMPDIR/world"
}

seed() { bash "$evals/seed.sh" "$@"; }

@test "the branch under review holds the side asked for, on the base" {
  seed net-price bug "$dir"
  seed net-price twin "$dir-2"

  [ "$(bash "$dir/repo/net.sh" 10 3)" = 13 ]
  [ "$(bash "$dir-2/repo/net.sh" 10 3)" = 7 ]
  [ "$(git -C "$dir/repo" diff --name-only main change)" = net.sh ]
  [ "$(git -C "$dir/repo" log --format=%s change)" = "Add a script that prints the net price"$'\n'"Initial commit" ]
}

@test "stdout is the reviewer's prompt and nothing else" {
  run -0 --separate-stderr seed net-price bug "$dir"

  [ "${lines[0]}" = "Reviewer: regressions" ]
  [[ $output != *"next: state next"* ]] || fail "the kernel's chatter is in the prompt"
}

@test "one side has the same commits and prompt each time, whatever git config the caller has" {
  seed net-price bug "$dir" >"$BATS_TEST_TMPDIR/first"
  git config --file "$BATS_TEST_TMPDIR/gitconfig" user.name someone
  GIT_CONFIG_GLOBAL="$BATS_TEST_TMPDIR/gitconfig" GIT_AUTHOR_NAME=other \
    seed net-price bug "$dir-2" >"$BATS_TEST_TMPDIR/second"

  [ "$(git -C "$dir/repo" rev-parse main change)" = "$(git -C "$dir-2/repo" rev-parse main change)" ]
  diff "$BATS_TEST_TMPDIR/first" "$BATS_TEST_TMPDIR/second"
}

@test "ids.json holds the repository as cwd, and no more" {
  seed net-price twin "$dir"

  [ "$(jq -c . "$dir/ids.json")" = "{\"cwd\":\"$dir/repo\"}" ]
}

@test "the run store, the ctx store and the notes lie beside the world" {
  seed net-price bug "$dir"

  [ -s "$dir.store/state/kernel-v2.db" ]
  [ "$(cd "$dir" && printf '%s ' *)" = "home ids.json repo " ]
  [ "$(find "$dir/home" -type f)" = "$dir/home/.gitconfig" ]
}

@test "an unknown case, an unknown side and a missing dir are bad usage" {
  run -2 seed no-such-case bug "$dir"
  run -2 seed net-price fixed "$dir"
  run -2 seed net-price bug
}
