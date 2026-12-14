# shellcheck shell=bash
# Fails unless job $2 of workflow $1 sets the cache lines $expected in its env
# NIX_CONFIG and nowhere else in the job. $expected is the `extra-substituters`
# and `extra-trusted-public-keys` lines of lib/caches.nix's public caches.

workflow=$1 job=$2
: "${expected:?the expected cache lines}"

# The cache lines of the yq query $1 over the job.
lines() {
  yq '.jobs."'"$job"'"'"$1" "$workflow" | grep -E '^extra-(substituters|trusted-public-keys) ' || true
}

in_env=$(lines .env.NIX_CONFIG)
in_job=$(lines ' | .. | select(tag == "!!str")')
[ "$in_env" = "$expected" ] ||
  {
    echo "ERROR: $workflow job $job's env NIX_CONFIG differs from lib/caches.nix public caches" >&2
    exit 1
  }
[ "$in_job" = "$expected" ] ||
  {
    echo "ERROR: $workflow job $job sets the cache lines outside its env NIX_CONFIG" >&2
    exit 1
  }
