# shellcheck shell=bash
# Fails unless workflow $1 sets the cache lines $expected in its top-level env
# NIX_CONFIG and nowhere else. Every job reads that env, so a job that trusts
# only the public caches gets exactly them. $expected is the
# `extra-substituters` and `extra-trusted-public-keys` lines of
# lib/caches.nix's public caches.

workflow=$1
: "${expected:?the expected cache lines}"

# The cache lines of the yq query $1 over the workflow.
lines() {
  yq "$1" "$workflow" | grep -E '^extra-(substituters|trusted-public-keys) ' || true
}

in_env=$(lines .env.NIX_CONFIG)
in_workflow=$(lines '.. | select(tag == "!!str")')
[ "$in_env" = "$expected" ] ||
  {
    echo "ERROR: $workflow's top-level env NIX_CONFIG differs from lib/caches.nix public caches" >&2
    exit 1
  }
[ "$in_workflow" = "$expected" ] ||
  {
    echo "ERROR: $workflow sets the cache lines outside its top-level env NIX_CONFIG" >&2
    exit 1
  }
