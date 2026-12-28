#!/usr/bin/env bats
# The guard of the rules' `paths:`, against a small repository written here.

load ../tools/shell-check/test_helper.bash

setup() {
  script_on_path rule-paths "$BATS_TEST_DIRNAME/rule-paths.sh"
  cd "$BATS_TEST_TMPDIR" || return
  mkdir -p src/deep/deeper empty/folder
  touch src/deep/deeper/code.hs flake.nix
}

# The rule file $1, whose front matter is $2.
rule() {
  printf -- '---\n%s\n---\n\n## A rule\n' "$2" >"$1"
}

# The rule file $1 with each other argument as a glob of its `paths:`.
rule_on() {
  rule "$1" "paths:$(printf '\n  - "%s"' "${@:2}")"
}

@test "globs that each match a file pass" {
  rule_on live.md 'src/**' '**/*.hs' 'src/*/deeper/code.hs' flake.nix
  rule-paths live.md
}

@test "a wildcard reaches a file in a dot folder" {
  mkdir .github
  touch .github/ci.yml
  rule_on dot.md '**/*.yml'
  rule-paths dot.md
}

@test "a glob that matches nothing fails, though the others match" {
  rule_on dead.md 'src/**' 'gone/**' flake.nix
  run rule-paths dead.md
  [ "$status" -eq 1 ]
  [ "$output" = "ERROR: dead.md: no file matches gone/**" ]
}

@test "a path without a wildcard that names no file fails" {
  rule_on dead.md gone.nix
  run rule-paths dead.md
  [ "$status" -eq 1 ]
  [ "$output" = "ERROR: dead.md: no file matches gone.nix" ]
}

@test "a glob that matches only folders fails" {
  rule_on folders.md 'empty/**'
  run rule-paths folders.md
  [ "$status" -eq 1 ]
  [ "$output" = "ERROR: folders.md: no file matches empty/**" ]
}

@test "a rule without paths: fails" {
  rule none.md 'description: A rule'
  run rule-paths none.md
  [ "$status" -eq 1 ]
  [[ "$output" == *"ERROR: none.md has no readable paths: list"* ]]
}

@test "a paths: that is no list fails" {
  rule text.md 'paths: "src/**"'
  run rule-paths text.md
  [ "$status" -eq 1 ]
  [[ "$output" == *"ERROR: text.md has no readable paths: list"* ]]
}

@test "front matter that is not YAML fails" {
  rule broken.md 'paths: ["src/**"'
  run rule-paths broken.md
  [ "$status" -eq 1 ]
  [[ "$output" == *"ERROR: broken.md has no readable paths: list"* ]]
}

@test "every bad rule is named in one run" {
  rule_on dead.md 'gone/**'
  rule none.md 'description: A rule'
  rule_on live.md flake.nix
  run rule-paths dead.md none.md live.md
  [ "$status" -eq 1 ]
  [[ "$output" == *"dead.md: no file matches gone/**"* ]]
  [[ "$output" == *"none.md has no readable paths: list"* ]]
  [[ "$output" != *live.md* ]]
}
