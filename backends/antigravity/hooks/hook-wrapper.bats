#!/usr/bin/env bats
# shellcheck disable=SC2016,SC2030,SC2031,SC2312 # the bodies expand in the translator, each test is its own subshell, and a masked failure fails the assertion around it

load ../../../tools/shell-check/test_helper

max_bytes=1048576
own_deny='{"decision":"deny","reason":"the hook gave no answer"}'

setup() {
  script_on_path hook-wrapper "$BATS_TEST_DIRNAME/hook-wrapper.sh"
  export WORK="$BATS_TEST_TMPDIR" TMPDIR="$BATS_TEST_TMPDIR/tmp"
  mkdir "$TMPDIR"
  # Generous: only the tests of a hang wait for a limit, and set their own.
  limit=60 grace=5
}

# The translator, with $1 as its body.
translator() { stub translator "$1"; }

# bats' own fd 3 is closed: a process left behind would hold it.
hook() {
  hook-wrapper "$limit" "$grace" "$max_bytes" translator config.json reviewer "$1" 3>&-
}

# The PreToolUse line of a hooks.json, run as agy runs it.
hook_line() {
  sh -c "unset BASH_ENV; hook-wrapper $limit $grace $max_bytes translator config.json reviewer PreToolUse || printf '%s\n' '$own_deny'" 3>&-
}

# PreToolUse gives nothing and fails, and the whole line then gives its own deny.
assert_refused() {
  run --separate-stderr hook PreToolUse
  [ "$status" -eq 1 ]
  [ "$output" = "" ]

  run --separate-stderr hook_line
  [ "$status" -eq 0 ]
  [ "$output" = "$own_deny" ]
}

@test "an allow and a deny get out, in one compact line" {
  translator 'echo "{\"decision\": \"allow\"}"'
  run --separate-stderr hook_line
  [ "$status" -eq 0 ]
  [ "$output" = '{"decision":"allow"}' ]

  translator 'printf "{\"decision\": \"deny\",\n \"reason\": \"no é\"}"'
  run --separate-stderr hook_line
  [ "$status" -eq 0 ]
  [ "$output" = '{"decision":"deny","reason":"no é"}' ]
}

@test "the translator gets the config, the role, the event and the payload" {
  translator 'echo "$1 $2 $3 $(cat)"'

  run --separate-stderr hook Stop <<<'{"a":1}'

  [ "$output" = 'config.json reviewer Stop {"a":1}' ]
}

@test "a crash is refused, also after an allow" {
  translator 'exit 3'
  assert_refused

  translator 'echo "{\"decision\":\"allow\"}"; exit 3'
  assert_refused
}

@test "a hang is refused, also after an allow" {
  limit=0.3
  translator 'echo "{\"decision\":\"allow\"}"; sleep 60'
  assert_refused
}

@test "a hang that ignores SIGTERM is refused" {
  limit=0.3 grace=0.3
  translator 'trap "" TERM; echo "{\"decision\":\"allow\"}"; sleep 20; touch "$WORK/survived"'
  assert_refused
  [ ! -e "$WORK/survived" ]
}

@test "a process left behind with stdout and stderr open does not hold the answer" {
  translator 'sleep 20 & echo $! >"$WORK/left"; echo "{\"decision\":\"deny\",\"reason\":\"no\"}"'

  run hook_line

  [ "$output" = '{"decision":"deny","reason":"no"}' ]
  alive "$(cat "$WORK/left")" || fail "the hook waited for the process left behind"
  kill "$(cat "$WORK/left")"
}

@test "a missing translator is refused" {
  assert_refused
}

@test "anything but one whole verdict is refused" {
  local answer
  for answer in \
    '' '{}' '[]' 'null' '"allow"' 'allow' \
    '{"decision":"allow"' '{"decision":"deny","reason":"cut o' \
    '{"decision":"ask"}' '{"decision":["allow"]}' '[{"decision":"allow"}]' \
    '{"decision":"allow"}{"decision":"allow"}' '{"decision":"allow"} noise' \
    '\xff{"decision":"allow"}' '{"decision":"allow\xff"}'; do
    echo "answer: $answer"
    translator "printf '$answer'"
    assert_refused
  done
}

@test "a deny with bad UTF-8 in its reason is still a deny" {
  translator 'printf "{\"decision\":\"deny\",\"reason\":\"a\xff\"}"'

  run --separate-stderr hook_line

  [ "$status" -eq 0 ]
  [ "$(jq -r .decision <<<"$output")" = deny ]
}

@test "an answer is refused from the cap on" {
  # 20 bytes and the newline.
  translator 'echo "{\"decision\":\"allow\"}"'
  max_bytes=22
  run --separate-stderr hook PreToolUse
  [ "$output" = '{"decision":"allow"}' ]

  max_bytes=21
  assert_refused
}

@test "a deny over 1 MiB is refused by the hook line" {
  translator 'printf "{\"decision\":\"deny\",\"reason\":\"%s\"}" "$(head -c 1048576 /dev/zero | tr "\0" x)"'
  assert_refused
}

@test "a deny that grows over the cap when rewritten is refused" {
  # One DEL byte is read, six bytes of \u007f are written.
  translator 'printf "{\"decision\":\"deny\",\"reason\":\"%s\"}" "$(head -c 200000 /dev/zero | tr "\0" "\177")"'
  assert_refused
}

@test "another event's answer gets out as it is" {
  translator 'echo "{\"injectSteps\": []}"'

  run --separate-stderr hook PreInvocation

  [ "$status" -eq 0 ]
  [ "$output" = '{"injectSteps": []}' ]
}

# The translator names these as sent in its answer, then runs $1.
sent_notes() {
  touch "$WORK/a note" "$WORK/second"
  translator 'printf "%s\0" "$WORK/a note" "$WORK/second" >"$4"; echo "{\"injectSteps\":[]}"; '"$1"
}

@test "the sent notes go once their answer is out, and no other" {
  sent_notes true
  touch "$WORK/waiting"

  run --separate-stderr hook PreInvocation

  [ "$status" -eq 0 ]
  [ "$output" = '{"injectSteps":[]}' ]
  [ ! -e "$WORK/a note" ]
  [ ! -e "$WORK/second" ]
  [ -e "$WORK/waiting" ]
}

@test "the sent notes stay when their answer does not get out" {
  sent_notes 'exit 3'
  hook PreInvocation
  [ -e "$WORK/a note" ]

  sent_notes true
  max_bytes=5 hook PreInvocation
  [ -e "$WORK/a note" ]

  # Nobody reads the answer.
  hook PreInvocation >&-
  [ -e "$WORK/a note" ]
  [ -e "$WORK/second" ]
}

@test "a sent note that cannot be removed changes no answer" {
  sent_notes true
  rm "$WORK/a note"
  mkdir "$WORK/a note"

  run --separate-stderr hook PreInvocation

  [ "$status" -eq 0 ]
  [ "$output" = '{"injectSteps":[]}' ]
  [ ! -e "$WORK/second" ]
}

@test "another event that fails gives no answer and exits 0" {
  translator 'echo "{\"injectSteps\":[]}"; exit 3'
  run --separate-stderr hook PreInvocation
  [ "$status" -eq 0 ]
  [ "$output" = "" ]

  max_bytes=5
  translator 'echo "{\"injectSteps\":[]}"'
  run --separate-stderr hook UserPromptSubmit
  [ "$status" -eq 0 ]
  [ "$output" = "" ]

  TMPDIR="$WORK/missing"
  run --separate-stderr hook UserPromptSubmit
  [ "$status" -eq 0 ]
  [ "$output" = "" ]
}

@test "no place for the answer is refused" {
  translator 'echo "{\"decision\":\"allow\"}"'
  TMPDIR="$WORK/missing"
  assert_refused
}

@test "what the translator says on stderr gets out, and no file stays" {
  translator 'echo broken >&2; exit 3'

  run --separate-stderr hook PreToolUse

  # shellcheck disable=SC2154 # run sets it
  [[ "$stderr" == *broken*'no answer to PreToolUse, status 3'* ]]
  [ -z "$(ls -A "$TMPDIR")" ]
}

@test "the first hook of a launch answers under env.sh, and its programs do not see it" {
  export BASH_ENV="$BATS_TEST_DIRNAME/env.sh" STATE_SESSION=outer XDG_STATE_HOME="$WORK/state"
  export ANTIGRAVITY_CONVERSATION_ID=11111111-1111-4111-8111-111111111111
  translator 'printf "{\"decision\":\"deny\",\"reason\":\"%s\"}" "${BASH_ENV-none} ${STATE_SESSION-none}"'

  run --separate-stderr hook_line

  [ "$output" = '{"decision":"deny","reason":"none none"}' ]
}
