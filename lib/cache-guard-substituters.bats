#!/usr/bin/env bats
# The cache guard, against small workflows written here.

load ../programs/shell-check/test_helper.bash

setup() {
  script_on_path cache-guard-substituters "$BATS_TEST_DIRNAME/cache-guard-substituters.sh"
  cd "$BATS_TEST_TMPDIR" || return
  export expected='extra-substituters = https://a.example https://b.example
extra-trusted-public-keys = a:1 b:2'
}

# A workflow with the top-level lines $1, a job env $2 and the install step
# extra_nix_config $3.
workflow() {
  cat >wf.yml <<EOF
$1
jobs:
  review:
    runs-on: ubuntu-latest
$2
    steps:
      - uses: cachix/install-nix-action@v31
        with:
          extra_nix_config: |
            experimental-features = nix-command flakes
$3
EOF
}

good_env='env:
  NIX_CONFIG: |
    fallback = true
    extra-substituters = https://a.example https://b.example
    extra-trusted-public-keys = a:1 b:2'

@test "a workflow with the cache lines only in its top-level env NIX_CONFIG passes" {
  workflow "$good_env" '' ''
  cache-guard-substituters wf.yml
}

@test "a workflow with the cache lines only in extra_nix_config fails" {
  workflow '' '' '            extra-substituters = https://a.example https://b.example
            extra-trusted-public-keys = a:1 b:2'
  run cache-guard-substituters wf.yml
  [ "$status" -eq 1 ]
  [[ "$output" == *"env NIX_CONFIG differs"* ]]
}

@test "the cache lines in a job's env NIX_CONFIG only fail" {
  workflow '' '    env:
      NIX_CONFIG: |
        extra-substituters = https://a.example https://b.example
        extra-trusted-public-keys = a:1 b:2' ''
  run cache-guard-substituters wf.yml
  [ "$status" -eq 1 ]
  [[ "$output" == *"env NIX_CONFIG differs"* ]]
}

@test "a stale cache line beside a good NIX_CONFIG fails" {
  workflow "$good_env" '' '            extra-substituters = https://a.example'
  run cache-guard-substituters wf.yml
  [ "$status" -eq 1 ]
  [[ "$output" == *"outside its top-level env NIX_CONFIG"* ]]
}

@test "a NIX_CONFIG whose cache list differs fails" {
  workflow 'env:
  NIX_CONFIG: |
    extra-substituters = https://a.example
    extra-trusted-public-keys = a:1' '' ''
  run cache-guard-substituters wf.yml
  [ "$status" -eq 1 ]
  [[ "$output" == *"env NIX_CONFIG differs"* ]]
}
