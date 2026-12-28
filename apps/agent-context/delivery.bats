#!/usr/bin/env bats
# delivery.sh over one captured request, with the real agent-context: it runs in
# checks.agent-context (check.nix), which has it.

bats_load_library test_helper.bash

setup() {
  cd "$BATS_TEST_TMPDIR" || return
  script_on_path delivery "$BATS_TEST_DIRNAME/delivery.sh"
  export client=claude manifest=$PWD/manifest.json expected=$PWD/expected.json
  export captures=$PWD/captures records=$PWD/records built=$PWD/built
  printf '# Role\nBe brief.\n' >role.md
  printf -- '---\ntools: Read\n---\n\n# Role\nBe brief.\n' >installed.md
  jq -n --arg dir "$PWD" '{
    texts: {"role.md": {file: "\($dir)/role.md", kind: "markdown"}},
    contexts: {"role/r": ["role.md"]},
    installed: {local: {
      configDir: "~/.claude", everyAgent: [], preloads: "message",
      files: {"\($dir)/installed.md": {context: "role/r"}}
    }}
  }' >"$manifest"
  echo '{"notCaptured": {}, "deviations": {}}' >"$expected"
  capture "You are an agent." "$(<role.md)"
  mkdir "$records"
}

# The request of role/r in the flavor `local`, with these system texts.
capture() {
  mkdir -p "$captures/local/role"
  jq -n '{
    flavor: "local", name: "role/r", system: $ARGS.positional, messages: [], sent: [],
    tools: ["Read", "SubagentHandback" | {name: ., description: "Runs", schema: {}}]
  }' --args "$@" >"$captures/local/role/r.json"
}

# Commits the record of the capture as it is now, as `--update` does.
commit_record() {
  out=$built delivery record
  cp "$built"/* "$records"
}

@test "the check passes on the committed record of every captured flavor" {
  commit_record

  out=$PWD/out run delivery check

  [ "$status" -eq 0 ]
  [ "$(<out)" = "claude-delivery: 1 requests PASS" ]
}

@test "a new word of the client fails the check, which names the flavor, each cause and the update" {
  commit_record
  capture "You are a kind agent." "$(<role.md)"
  rm -r "$built"
  out=$built delivery record

  out=$PWD/out run delivery check

  [ "$status" -eq 1 ]
  [[ $output == *"claude-delivery: the record of local changed"* ]]
  [[ $output == *"the client changed"* ]]
  [[ $output == *"a role, a skill or a tool grant"* ]]
  [[ $output == *"the denied tools or auto mode rules"* ]]
  [[ $output == *"\`spawn_agents\` tool"* ]]
  [[ $output == *"just probe-agents-hooks --update"* ]]
  [ ! -e out ]
}

@test "a lost text of ours fails the record with every finding, and offers no update" {
  capture "You are an agent."
  echo '{"notCaptured": {"gone": "all"}, "deviations": {}}' >"$expected"

  out=$built run delivery record

  [ "$status" -eq 1 ]
  [[ $output == *"local role/r: lost role.md"* ]]
  [[ $output == *"notCaptured has gone"* ]]
  [[ $output == *"OUR text"* ]]
  [[ $output == *".claude-delivery.prints"* ]]
  [[ $output != *--update* ]]
  [ ! -e "$built" ]
}

@test "a request with a lost text still prints" {
  capture "You are an agent."

  out=$PWD/prints delivery prints

  grep -qx "role/r, flavor local" prints/local/role/r.txt
  grep -qx "You are an agent." prints/local/role/r.txt
}

@test "a capture that cannot be read is an error, not a finding" {
  echo '{}' >"$captures/local/role/r.json"

  out=$built run delivery record

  [ "$status" -eq 2 ]
  [[ $output != *"OUR text"* ]]
}

@test "a committed record that cannot be read is an error, and offers no update" {
  commit_record
  echo "<<<<<<< ours" >"$records/local.lock"

  out=$PWD/out run delivery check

  [ "$status" -eq 2 ]
  [[ $output != *--update* ]]
}

@test "a flavor with no record and a record with no flavor both fail by name" {
  commit_record
  mv "$records/local.lock" "$records/gone.lock"

  out=$PWD/out run delivery check

  [ "$status" -eq 1 ]
  [[ $output == *"local is captured, but has no records/local.lock"* ]]
  [[ $output == *"records/gone.lock is the record of no captured flavor"* ]]
  [[ $output == *"just probe-agents-hooks --update"* ]]
}
