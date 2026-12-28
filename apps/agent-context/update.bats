#!/usr/bin/env bats
# update.sh on scratch repositories, with the real agent-context: it runs in
# checks.agent-context (check.nix), which has it.

bats_load_library test_helper.bash

setup() {
  export GIT_AUTHOR_NAME=t GIT_AUTHOR_EMAIL=t@t GIT_COMMITTER_NAME=t GIT_COMMITTER_EMAIL=t@t
  export built="$BATS_TEST_TMPDIR/built.lock"
  lock=apps/agent-context/contexts.lock
  script_on_path update "$BATS_TEST_DIRNAME/update.sh"
  git init -q --initial-branch=main "$BATS_TEST_TMPDIR/repo"
  cd "$BATS_TEST_TMPDIR/repo" || return
  mkdir -p apps/agent-context
}

# Writes the text, and builds its lock as check.nix does.
write_text() {
  printf '# Rules\n%s\n' "$1" >rules.md
  jq -n --arg file "$PWD/rules.md" \
    '{texts: {"rules.md": {$file, kind: "markdown"}}, contexts: {"lead/plain": ["rules.md"]}, installed: {}}' \
    >"$BATS_TEST_TMPDIR/manifest.json"
  agent-context lock "$BATS_TEST_TMPDIR/manifest.json" >"$built"
}

commit() {
  git add .
  git commit -qm "$1"
}

commit_text() {
  write_text "$1"
  cp "$built" "$lock"
  commit "$1"
}

@test "a lock in conflict is written, and a second run changes nothing" {
  commit_text "Be brief."
  git switch -qc ours
  commit_text "Be very brief."
  git switch -q main
  commit_text "Be kind."
  git switch -q ours
  run ! git merge -q main
  grep -q '^<<<<<<<' "$lock"
  write_text "Be very brief and kind."

  update --base main >"$BATS_TEST_TMPDIR/first"
  cmp "$built" "$lock"
  update --base main >"$BATS_TEST_TMPDIR/second"

  cmp "$built" "$lock"
  cmp "$BATS_TEST_TMPDIR/first" "$BATS_TEST_TMPDIR/second"
  # The report, then the text's diff, against the side merged in.
  grep -qx '  rules.md > Rules' "$BATS_TEST_TMPDIR/first"
  grep -qx -- '-Be kind.' "$BATS_TEST_TMPDIR/first"
  grep -qx -- '+Be very brief and kind.' "$BATS_TEST_TMPDIR/first"
}

@test "a base lock this version cannot read is said, and the lock still written" {
  write_text "Be brief."
  echo "an older format" >"$lock"
  commit "older"
  write_text "Be kind."

  run --separate-stderr update --base main

  [ "$status" -eq 0 ]
  [[ $stderr == *"not a lock"* ]]
  [[ $output == *"+Be kind."* ]]
  cmp "$built" "$lock"
}

@test "a base that does not exist ends the update, and the lock stays as it was" {
  write_text "Be brief."
  echo "the lock before" >"$lock"
  commit "before"

  run --separate-stderr update --base gone

  [ "$status" -eq 2 ]
  [[ $stderr == *gone* ]]
  grep -qx "the lock before" "$lock"
}
