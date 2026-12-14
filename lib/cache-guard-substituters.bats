#!/usr/bin/env bats
# The cache guard, against small workflows written here.

load ../programs/shell-check/test_helper.bash

setup() {
  script_on_path cache-guard-substituters "$BATS_TEST_DIRNAME/cache-guard-substituters.sh"
  cd "$BATS_TEST_TMPDIR" || return
  export expected='extra-substituters = https://a.example https://b.example
extra-trusted-public-keys = a:1 b:2'
}

# A workflow whose review job has the env NIX_CONFIG $1 and the install step
# extra_nix_config $2.
workflow() {
  cat >wf.yml <<EOF
jobs:
  review:
    runs-on: ubuntu-latest
$1
    steps:
      - uses: cachix/install-nix-action@v31
        with:
          extra_nix_config: |
            experimental-features = nix-command flakes
$2
EOF
}

good_env='    env:
      NIX_CONFIG: |
        fallback = true
        extra-substituters = https://a.example https://b.example
        extra-trusted-public-keys = a:1 b:2'

@test "a job with the cache lines only in its env NIX_CONFIG passes" {
  workflow "$good_env" ''
  cache-guard-substituters wf.yml review
}

@test "a job with the cache lines only in extra_nix_config fails" {
  workflow '' '            extra-substituters = https://a.example https://b.example
            extra-trusted-public-keys = a:1 b:2'
  run cache-guard-substituters wf.yml review
  [ "$status" -eq 1 ]
  [[ "$output" == *"env NIX_CONFIG differs"* ]]
}

@test "a stale cache line beside a good NIX_CONFIG fails" {
  workflow "$good_env" '            extra-substituters = https://a.example'
  run cache-guard-substituters wf.yml review
  [ "$status" -eq 1 ]
  [[ "$output" == *"outside its env NIX_CONFIG"* ]]
}

@test "a NIX_CONFIG whose cache list differs fails" {
  workflow '    env:
      NIX_CONFIG: |
        extra-substituters = https://a.example
        extra-trusted-public-keys = a:1' ''
  run cache-guard-substituters wf.yml review
  [ "$status" -eq 1 ]
  [[ "$output" == *"env NIX_CONFIG differs"* ]]
}
