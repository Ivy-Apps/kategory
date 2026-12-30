#!/usr/bin/env bats
# relay-host.sh: the relay a Kategory session gets, by where it starts.
# link.bats runs it inside the whole wrapper.

load ../../../tools/shell-check/test_helper

# relay_for [NAME=value...]: the AGENT_RELAY a program started after the
# fragment finds, or "unset". None of the variables leaks in from the terminal the
# suite runs in.
relay_for() {
  env -u HERDR_PANE_ID -u HC_TERMINAL_ID -u AGENT_RELAY "$@" bash -euo pipefail -c \
    "source '$BATS_TEST_DIRNAME/relay-host.sh'; bash -c 'echo \"<\${AGENT_RELAY-unset}>\"'"
}

@test "names the relay in a HERDR tab" {
  run relay_for HERDR_PANE_ID=p_1

  [ "$output" = "<claude-kategory-relay>" ]
}

@test "names the relay in a desktop HERDR tab" {
  run relay_for HC_TERMINAL_ID=t_1

  [ "$output" = "<claude-kategory-relay>" ]
}

@test "names none outside HERDR" {
  run relay_for

  [ "$output" = "<unset>" ]
}

@test "names none for an empty HERDR marker" {
  run relay_for HERDR_PANE_ID=

  [ "$output" = "<unset>" ]
}

@test "names none for an empty desktop HERDR marker" {
  run relay_for HC_TERMINAL_ID=

  [ "$output" = "<unset>" ]
}

@test "keeps the user's own relay in a HERDR tab" {
  run relay_for HERDR_PANE_ID=p_1 AGENT_RELAY=claude-relay

  [ "$output" = "<claude-relay>" ]
}

@test "keeps an empty relay, which turns it off, in a HERDR tab" {
  run relay_for HERDR_PANE_ID=p_1 AGENT_RELAY=

  [ "$output" = "<>" ]
}
