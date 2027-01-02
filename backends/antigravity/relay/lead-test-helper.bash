# shellcheck shell=bash
# The lead that the suites here message, wake and replace. A suite loads
# tools/shell-check/test_helper first.

export lead=11111111-1111-4111-8111-111111111111
export launch=33333333-3333-4333-8333-333333333333

# The lead's agy runs: a hook of its launch has answered, $address holds its
# address, and a fake `agy` puts what it is told to send in $WORK/inbox. Sets
# $store too, the folder of the hooks' files.
# shellcheck disable=SC2016 # the fake's body expands when it runs
reachable_lead() {
  export store=$XDG_STATE_HOME/kategory-antigravity
  export address=$store/addresses/$launch
  mkdir -p "$store/launches" "$store/addresses"
  printf %s "$launch" >"$store/launches/$lead"
  printf 'ANTIGRAVITY_LS_ADDRESS=127.0.0.1:4242\nANTIGRAVITY_CSRF_TOKEN=token\n' >"$address"
  stub agy '[ "$1 $2 $ANTIGRAVITY_CSRF_TOKEN" = "agentapi send-message token" ] || exit 1
printf "%s: %s\n" "$3" "$4" >>"$WORK/inbox"'
}
