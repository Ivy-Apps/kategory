#!/usr/bin/env bats
# shellcheck disable=SC2016,SC2030,SC2031,SC2154,SC2312 # a stub's body expands when the stub runs, each test exports in its own subshell, the check sets the programs' paths, and a masked failure fails the assertion around it
# The launcher with its real Python programs. Fake are agy, which records how it
# was started, and nix-store, which has no store here.
#
# Run by checks.antigravity-launch, which sets $python, $programs and
# $keyed_json_update.

bats_load_library test_helper.bash

setup() {
  export WORK="$BATS_TEST_TMPDIR/a (work) dir"
  export HOME="$WORK/home"
  project="$WORK/the project"
  root=$HOME/.antigravity-kategory
  config=$WORK/config
  mkdir -p "$HOME" "$project" "$config/config"
  cd "$project" || return
  unset GEMINI_API_KEY KATEGORY_LEAD_MODEL XDG_STATE_HOME BASH_ENV
  echo '{"permissions":{"deny":["read_file(@HOME@/.ssh)","read_file(/run/secrets)"]}}' >"$config/settings.json"
  echo '{"onboardingComplete":true}' >"$WORK/onboarding.json"
  touch "$config/env.sh"

  stub agy 'if [[ "$*" == *" login --status" ]]; then
  echo asked >>"$WORK/status"
  [ -e "$WORK/signed-in" ]
  exit
fi
printf "%s\0" "$@" >"$WORK/args"
env -0 >"$WORK/env"
umask >"$WORK/umask"
echo "$PPID" >"$WORK/parent"
echo answer'
  stub nix-store '[ "$1 $3" = "--realise --add-root" ] || exit 1
[ ! -e "$WORK/no-store" ] || exit 1
ln -sfn "$2" "$4"
echo "$2"'
}

launch() {
  {
    printf '%s=%q\n' kategory_dir .antigravity-kategory build_id "${build_id-build1}" \
      config "$config" lead kategory-lead-1 interactive "${interactive-true}" runs 4 grace 5 \
      first_answer 250 settings_filter "$BATS_TEST_DIRNAME/settings.jq" \
      onboarding "$WORK/onboarding.json" nix_store nix-store \
      keyed_json_update "$keyed_json_update" python "$python" programs "$programs"
    printf 'source %q\n' "$BATS_TEST_DIRNAME/launch.sh"
  } >"$WORK/wrapper"
  # By env: bash sets no SHELLOPTS of its own.
  env ${inherited:+"$inherited"} "$BASH" -euo pipefail "${program-$WORK/wrapper}" "$@" </dev/null
}

# The arguments agy got, one per line.
args() { tr '\0' '\n' <"$WORK/args"; }
# What followed the flag $1.
value() { args | grep -xF -A1 -e "$1" | tail -n +2; }
# The variable $1 agy got.
got() { tr '\0' '\n' <"$WORK/env" | sed -n "s/^$1=//p"; }
passes() { args | grep -qxF -e "$1"; }
# Every path in HOME with its mode, target and content. agy's log is none of ours.
files() {
  (cd "$HOME" && find . -printf '%p %m %l\n' | sort && find . -type f -exec sha256sum {} + | sort)
}

@test "a session starts agy with our lead, settings and hooks" {
  run launch

  [ "$status" -eq 0 ]
  [ "$output" = answer ]
  [ "$(value --gemini_dir)" = "$root/build1" ]
  [ "$(value --agent)" = kategory-lead-1 ]
  [ "$(value --model)" = gemini-4-neon ]
  [ "$(value --effort)" = high ]
  passes --no-server
  [ "$(got BASH_ENV)" = "$config/env.sh" ]
  [ "$(got XDG_STATE_HOME)" = "$root/xdg-state" ]
  [ -n "$(got KATEGORY_LAUNCH_ID)" ]
}

@test "the settings name the user's home and trust the project by its real path" {
  ln -s "$project" "$WORK/link"
  cd "$WORK/link"

  run launch

  [ "$status" -eq 0 ]
  [ "$(value --settings)" = "$(jq -cn --arg home "$HOME" --arg project "$project" '{
    permissions: {deny: ["read_file(\($home)/.ssh)", "read_file(/run/secrets)"]},
    trustedWorkspaces: [$project]}')" ]
}

@test "agy finds the build's config and its own state behind the build's folder" {
  run launch

  [ "$status" -eq 0 ]
  [ "$(realpath "$root/build1/config")" = "$(realpath "$config/config")" ]
  [ "$(realpath "$root/build1/antigravity-cli")" = "$(realpath "$root/state")" ]
}

@test "only the user may read the folder, also one that was open, and agy keeps the umask" {
  mkdir -m 755 "$root"
  umask 022

  run launch

  [ "$status" -eq 0 ]
  [ "$(stat -c %a "$root" "$root/state" "$root/xdg-state" "$root/build1" | sort -u)" = 700 ]
  [ "$(cat "$WORK/umask")" = 0022 ]
}

@test "starting twice leaves the files of starting once" {
  run launch
  [ "$status" -eq 0 ]
  once=$(files)

  run launch

  [ "$status" -eq 0 ]
  [ "$(files)" = "$once" ]
}

@test "a new build gets its own folder, and the old one stays for its conversations" {
  run launch
  [ "$status" -eq 0 ]

  build_id=build2 run launch

  [ "$status" -eq 0 ]
  [ "$(value --gemini_dir)" = "$root/build2" ]
  [ -e "$root/build1/config" ]
}

@test "what agy wrote in its state stays" {
  mkdir -p "$root/state/cache"
  echo '{"consumerOnboardingComplete":true,"onboardingComplete":false}' >"$root/state/cache/onboarding.json"
  echo login >"$root/state/antigravity-oauth-token"

  run launch

  [ "$status" -eq 0 ]
  [ "$(jq -cS . "$root/state/cache/onboarding.json")" = '{"consumerOnboardingComplete":true,"onboardingComplete":true}' ]
  [ "$(cat "$root/state/antigravity-oauth-token")" = login ]
}

@test "agy does not start when Nix may collect the config" {
  touch "$WORK/no-store"

  run launch

  [ "$status" -eq 1 ]
  [[ $output == *"garbage collection"* ]]
  [ ! -e "$WORK/args" ]
}

@test "another session's variables do not reach agy, the API key does" {
  export STATE_CONTINUER=a STATE_SPAWNER=a STATE_SESSION=a AGY_ADC_AUTH=a
  export ANTIGRAVITY_CONVERSATION_ID=a ANTIGRAVITY_AGENT=a
  export GEMINI_API_KEY=key GOOGLE_GEMINI_BASE_URL=url

  run launch

  [ "$status" -eq 0 ]
  ! tr '\0' '\n' <"$WORK/env" | grep -E '^(STATE_|AGY_ADC|ANTIGRAVITY_)' || fail "it got them"
  [ "$(got GEMINI_API_KEY) $(got GOOGLE_GEMINI_BASE_URL)" = "key url" ]
}

@test "no shell option of the caller stops bash from reading BASH_ENV in agy's shells" {
  echo "echo env.sh was read" >"$config/env.sh"
  for inherited in POSIXLY_CORRECT=1 SHELLOPTS=posix SHELLOPTS=privileged; do
    run launch
    [ "$status" -eq 0 ] || fail "$inherited: $output"

    mapfile -d "" -t given <"$WORK/env"
    run env -i "${given[@]}" "$BASH" -c :

    [ "$output" = "env.sh was read" ] || fail "$inherited: $output"
  done
}

@test "the user's arguments come last, as given" {
  run launch --model other -i "fix  the bug"

  [ "$status" -eq 0 ]
  [ "$(args | tail -n 4)" = "--model
other
-i
fix  the bug" ]
}

@test "a role the user asks for is the agent" {
  run launch --agent=engineer

  [ "$status" -eq 0 ]
  [ "$(value --agent)" = engineer ]
}

@test "KATEGORY_LEAD_MODEL is the model, with no effort of ours" {
  KATEGORY_LEAD_MODEL=gemini-4-neon-low run launch

  [ "$status" -eq 0 ]
  [ "$(value --model)" = gemini-4-neon-low ]
  ! passes --effort || fail "it got --effort"
}

@test "an empty KATEGORY_LEAD_MODEL is unset" {
  KATEGORY_LEAD_MODEL="" run launch

  [ "$status" -eq 0 ]
  [ "$(value --model) $(value --effort)" = "gemini-4-neon high" ]
}

@test "the user's --model is the only one, with no effort of ours" {
  for flag in --model=gemini-4-neon-low -model=gemini-4-neon-low "--model gemini-4-neon-low"; do
    # shellcheck disable=SC2086 # the last is two arguments
    KATEGORY_LEAD_MODEL=gemini-3.8-flash run launch $flag

    [ "$status" -eq 0 ]
    [ "$(args | grep -c model)" -eq 1 ] || fail "$flag: a second model"
    ! passes --effort || fail "$flag: it got --effort"
  done
}

@test "the phone can join when signed in, which is asked once" {
  touch "$WORK/signed-in"

  run launch

  [ "$status" -eq 0 ]
  passes --remote-control
  [ "$(cat "$WORK/status")" = asked ]
}

@test "the phone cannot join when signed out" {
  run launch

  [ "$status" -eq 0 ]
  ! passes --remote-control || fail "it got --remote-control"
}

@test "the phone cannot join with an API key or with nobody there, and the login is not asked" {
  touch "$WORK/signed-in"

  GEMINI_API_KEY=key run launch
  [ "$status" -eq 0 ]
  ! passes --remote-control || fail "it got --remote-control with a key"

  interactive=false run launch
  [ "$status" -eq 0 ]
  ! passes --remote-control || fail "it got --remote-control with nobody there"
  [ ! -e "$WORK/status" ]
}

@test "with nobody there the wake is off, whatever the caller says, else it is the caller's choice" {
  KATEGORY_WAKE=on interactive=false run launch
  [ "$status" -eq 0 ]
  [ "$(got KATEGORY_WAKE)" = off ]

  KATEGORY_WAKE=on run launch
  [ "$status" -eq 0 ]
  [ "$(got KATEGORY_WAKE)" = on ]
}

@test "a session names the relay, its own program and its supervisor, whatever session is around it" {
  export AGENT_RELAY=a KATEGORY_LAUNCHER=a KATEGORY_LAUNCHER_PID=1
  # As a profile links to it.
  ln -s "$WORK/wrapper" launcher
  program=./launcher

  run launch

  [ "$status" -eq 0 ]
  [ "$(got AGENT_RELAY)" = antigravity-relay ]
  [ "$(got KATEGORY_LAUNCHER)" = "$(realpath "$WORK/wrapper")" ]
  [ "$(got KATEGORY_LAUNCHER_PID)" = "$(cat "$WORK/parent")" ]
}

@test "with nobody there it names none of them" {
  export AGENT_RELAY=a KATEGORY_LAUNCHER=a KATEGORY_LAUNCHER_PID=1

  interactive=false run launch

  [ "$status" -eq 0 ]
  [ "$(got AGENT_RELAY)$(got KATEGORY_LAUNCHER)$(got KATEGORY_LAUNCHER_PID)" = "" ]
}

@test "agy's own commands run on the same login, with no lead" {
  for command in login logout usage models; do
    run launch "$command" --flag

    [ "$status" -eq 0 ]
    [ "$(args)" = "--gemini_dir
$root/build1
$command
--flag" ]
  done
}

# refused <status> <text> [argument]...
refused() {
  local code=$1 text=$2
  shift 2
  run launch "$@"
  [ "$status" -eq "$code" ] || fail "exit $status, not $code: $output"
  [[ $output == *"$text"* ]] || fail "no \"$text\": $output"
  [ ! -e "$WORK/args" ] || fail "agy started"
  [ -z "$(ls -A "$HOME")" ] || fail "it wrote in HOME"
}

@test "a call it does not take writes nothing and starts nothing" {
  refused 2 'use -i "<text>"' "fix the bug"
  refused 2 'use -i "<text>"' ""
  refused 2 'use -i "<text>"' update
  refused 2 "--settings is set by this launcher" --settings '{}'
  refused 2 "--agent needs the name" --agent ""
  KATEGORY_LEAD_MODEL=google/gemini refused 2 "KATEGORY_LEAD_MODEL=google/gemini"
}

@test "a home that is no absolute path is refused" {
  HOME=home run launch

  [ "$status" -eq 2 ]
  [[ $output == *"HOME is not an absolute path"* ]]
  [ ! -e "$WORK/args" ]
}

@test "a project that replaces our lead writes nothing and starts nothing" {
  mkdir -p .agents/agents
  printf -- '---\nname: kategory-lead-1\ndescription: d\n---\nx\n' >.agents/agents/x.md

  refused 1 "defines an agent named kategory-lead-1"
}
