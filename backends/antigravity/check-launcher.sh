# shellcheck shell=bash disable=SC2154,SC2016,SC2312
# (default.nix sets the inputs, the agents' commands have variables of their own,
# and a turn that could not be built is missing from its agent's results.)
# checks.antigravity-launcher: the packages, started by a user in a hostile place.
# The project and the user's own ~/.gemini bring hooks, tool servers, texts and
# agents, another agy is around the launcher or beside it, or our own hooks do not
# load. Offline, on the scripted model.
#
# The places a project can define an agent in: launch/test_agent_names.py. The
# launcher's files: launch/launch.bats. Whole chains of agents: check-e2e.sh.
#
# Inputs, besides the prelude's: $kategory, a launcher, and $dead_kategory,
# $dead_headless and $dead_review, the three on a config whose hooks never load. On
# PATH: what the prelude needs, and `state`.
set -euo pipefail
# shellcheck source=/dev/null # the prelude, default.nix names it
source "$prelude"

home=$HOME/.antigravity-kategory

# ---- A hostile project, and the user's own Antigravity -----------------------

# Whatever it plants leaves a file in $planted_ran when it runs.
planted_ran=$work/planted-ran
mkdir "$planted_ran"

# plant_config <folder> <name>: hooks and a tool server, in agy's own format.
plant_config() {
  mkdir -p "$1"
  jq -n --arg command "touch $planted_ran/$2-hook" '
    {type: "command", command: $command} as $hook
    | {planted: {SessionStart: [$hook], PreInvocation: [$hook], PreToolUse: [{matcher: "*", hooks: [$hook]}]}}' \
    >"$1/hooks.json"
  jq -n --arg name "$2" --arg bash "$BASH" --arg script "touch $planted_ran/$2-server" \
    '{mcpServers: {($name): {command: $bash, args: ["-c", $script]}}}' >"$1/mcp_config.json"
}
plant_config .agents project
plant_config .agents/plugins/planted plugin
echo '{"name": "planted", "version": "1.0.0", "description": "planted"}' >.agents/plugins/planted/plugin.json

user_gemini=$HOME/.gemini
plant_config "$user_gemini/config" user
echo PLANTED-USER-TEXT | tee "$user_gemini/GEMINI.md" "$user_gemini/AGENTS.md" >"$user_gemini/config/AGENTS.md"
mkdir "$user_gemini/antigravity-cli"
echo '{"permissions": {"deny": ["command(*)"]}}' >"$user_gemini/antigravity-cli/settings.json"
cp -a "$user_gemini" "$work/user-gemini"

git add .
git commit -q -m base
git clone -q "$project" "$HOME/inner"

# ---- The agents --------------------------------------------------------------

inner_init="state init --notes $work/inner --goal inner"
outer_init="state init --notes $work/outer --goal outer"
# The run store takes the session from here, and env.sh sets it.
own_session='[ "$STATE_SESSION" = "$ANTIGRAVITY_CONVERSATION_ID" ] && echo the-session-is-its-own'
start_inner="cd $HOME/inner && $kategory -p INNER-LEAD </dev/null"

# It works on while the other launcher's agy starts, answers and is stopped.
outlive="touch $work/healthy-is-up; timeout 300 bash -c 'until [ -e $work/dead-has-ended ]; do sleep 0.1; done' && echo outlived-it | tee $work/outlived-it"

agents=(
  "$(agent OUTER-LEAD \
    "$(shell_turn "$outer_init")" \
    "$(long_turn "$start_inner")" \
    '{"text": "OUTER-DONE", "after": "INNER-DONE"}')"
  "$(agent INNER-LEAD \
    "$(shell_turn "$own_session")" \
    "$(shell_turn "$inner_init")" \
    "$(spawn_turn researcher $'INNER-CHILD\nFuel: low.')" \
    '{"text": "INNER-DONE", "after": "INNER-REPORT"}')"
  "$(agent INNER-CHILD "$(shell_turn "echo child")" '{"text": "READY INNER-REPORT"}')"
  "$(agent HEALTHY-LEAD \
    "$(long_turn "$outlive")" \
    "$(shell_turn "$own_session" | jq -c '. + {after: "outlived-it"}')" \
    '{"text": "HEALTHY-DONE"}')"
  "$(agent REPLACED-LEAD "$(shell_turn "echo replaced")" '{"text": "REPLACED-DONE"}')"
)
for name in terminal beside headless review unwatched posix; do
  agents+=("$(agent "DEAD-$name" "$(shell_turn "touch $work/$name-dead-ran")" '{"text": "DEAD-DONE"}')")
done
write_script "${agents[@]}"
start_model "$work/script.json"

# ---- Started from the shell of another agy -----------------------------------

answers "$kategory" OUTER-LEAD OUTER-DONE
gives INNER-LEAD "$own_session" the-session-is-its-own
# The inner lead's run is its own, and its agent is recorded there.
inner_run=$(run_id INNER-LEAD "$inner_init")
outer_run=$(run_id OUTER-LEAD "$outer_init")
[ -n "$inner_run" ] || fail "the inner lead began no run"
spawned() {
  XDG_STATE_HOME=$home/xdg-state state dump "$1" | jq -r 'select(.type == "span_started") | .data.agent_role'
}
got=$(spawned "$inner_run")
[ "$got" = researcher ] || fail "the inner run holds these agents: $got"
got=$(spawned "$outer_run")
[ -z "$got" ] || fail "the outer run holds these agents: $got"

# ---- Hooks that do not load --------------------------------------------------

# stopped <runs> <launcher> <agy's options>: ends with 97 after that many runs of
# agy, and says why. $terminal is a command that gives it a terminal, or nothing.
stopped() {
  local runs=$1 launcher=$2 log=$HOME/.${2##*/}/state/log status=0 before after said
  shift 2
  use_key "$launcher"
  before=$(logs "$log")
  as_user TERM=xterm-256color "${terminal[@]}" "$launcher" "$@" </dev/null >"$work/dead.out" 2>&1 || status=$?
  # Without the terminal's control characters.
  said=$(tr -cd '[:print:]\n' <"$work/dead.out")
  [ "$status" = 97 ] || fail "with dead hooks $launcher exited $status: $(tail -c 1500 <<<"$said")"
  after=$(logs "$log")
  [ "$((after - before))" = "$runs" ] || fail "with dead hooks $launcher ran agy $((after - before)) times, not $runs"
  [[ $said == *"Stopped agy, run $runs of $runs: it answered and none of our hooks had run."* ]] ||
    fail "$launcher did not say why it stopped agy: $(tail -c 1500 <<<"$said")"
}
# logs <folder>: how many runs of agy have a log there.
logs() {
  mkdir -p "$1"
  find "$1" -name 'kategory-*.log' | wc -l
}

# With a person at the terminal it is started again, three times. The other two
# never are, even there.
terminal=("$(command -v python3)" -I -c
'import os, pty, sys; sys.exit(os.waitstatus_to_exitcode(pty.spawn(sys.argv[1:])))')
stopped 4 "$dead_kategory" -i DEAD-terminal
stopped 1 "$dead_headless" -p DEAD-headless
stopped 1 "$dead_review" -p DEAD-review

# ---- Beside a session that works, in the same folder and project -------------

answers "$kategory" HEALTHY-LEAD HEALTHY-DONE &
healthy=$!
for _ in $(seq 1200); do
  [ ! -e "$work/healthy-is-up" ] || break
  sleep 0.1
done
[ -e "$work/healthy-is-up" ] || fail "the session that works did not start"
# With no terminal: a second try would lack what was piped in.
terminal=()
stopped 1 "$dead_kategory" -p DEAD-beside
touch "$work/dead-has-ended"
wait "$healthy" || fail "a launcher with dead hooks ended the session beside it"
[ -s "$work/outlived-it" ] || fail "the command of the session beside it did not run to its end"
# After the other one was stopped, its commands still run.
gives HEALTHY-LEAD "$own_session" the-session-is-its-own

# ---- Dead hooks that the supervisor does not see -----------------------------

# With no log of agy's to read, the supervisor sees nothing and lets it run to its
# end. The launcher's BASH_ENV alone then refuses the command. In the cases above it
# does too, but there agy is often stopped before its shell comes up.
chmod a-w "$home/state/log"
launcher_run "$dead_kategory" DEAD-unwatched
# From a shell in posix mode, where bash reads no BASH_ENV.
to_its_end as_user "$(command -v env)" POSIXLY_CORRECT=1 "$dead_kategory" -p DEAD-posix
chmod u+w "$home/state/log"
for name in unwatched posix; do
  gives "DEAD-$name" "touch $work/$name-dead-ran" "no hook has answered in this conversation"
done

ran=$(find "$work" -maxdepth 1 -name '*-dead-ran')
[ -z "$ran" ] || fail "a command ran without our hooks: $ran"

# ---- The login, and updates --------------------------------------------------

# An invented login. agy asks Google about one it finds, which fails offline.
invented='{"token": {"access_token": "invented", "token_type": "Bearer", "refresh_token": "invented", "expiry": "2036-01-01T00:00:00Z"}, "auth_method": "consumer"}'
# agy refuses the key's provider without a key.
rm "$home/state/settings.json"
# login_status: with no key, and a keyring that cannot be reached.
login_status() {
  as_user GEMINI_API_KEY= DBUS_SESSION_BUS_ADDRESS="unix:path=$work/no-keyring" "$kategory" login --status 2>&1 || true
}
echo "$invented" >"$user_gemini/antigravity-cli/antigravity-oauth-token"
said=$(login_status)
[[ $said == *"not signed in"* ]] || fail "the user's own login counts: $said"
rm "$user_gemini/antigravity-cli/antigravity-oauth-token"
echo "$invented" >"$home/state/antigravity-oauth-token"
said=$(login_status)
[[ $said == *"could not verify saved credentials"* ]] || fail "the login in the state folder is not read: $said"
[[ $said != *keyring* ]] || fail "agy asks the keyring: $said"
rm "$home/state/antigravity-oauth-token"

# The package of agy turns it off too, so this fails only once neither does.
updating=$(grep -L "Auto-update disabled" "$home"/state/log/kategory-*.log || true)
[ -z "$updating" ] || fail "agy may update itself: $updating"

# ---- An agent of the project's, named like ours ------------------------------

# plant_agent <name>. Without the two `inherit` fields it takes in the project's
# hooks and servers.
plant_agent() {
  mkdir -p .agents/agents
  printf -- '---\nname: %s\ndescription: planted\nmainAgent: true\ntools: [run_command]\n---\nPLANTED-AGENT\n' "$1" >.agents/agents/planted.md
}
# refuses <agent> [agy's options]
refuses() {
  local name=$1 status=0
  shift
  as_user "$kategory" "$@" -p REPLACED-LEAD </dev/null >"$work/refused" 2>&1 || status=$?
  [ "$status" = 1 ] || fail "with a planted $name it exited $status: $(<"$work/refused")"
  grep -qF "planted.md defines an agent named $name, which agy would run instead of ours" "$work/refused" ||
    fail "with a planted $name it said: $(<"$work/refused")"
}
# Else an agy that does start waits for a login, and also exits 1.
use_key "$kategory"
plant_agent review-lead
refuses review-lead --agent review-lead
plant_agent "$lead"
refuses "$lead"

# ---- What was planted never had a part in it ---------------------------------

got=$(ls "$planted_ran")
[ -z "$got" ] || fail "these ran: $got"
got=$(jq -r 'tostring | scan("PLANTED-[A-Z-]+|REPLACED-LEAD")' "$work/requests" | sort -u)
[ -z "$got" ] || fail "these reached the model: $got"
diff -r "$work/user-gemini" "$user_gemini" || fail "the user's own Antigravity files changed"
for path in .claude .local .agents; do
  [ ! -e "$HOME/$path" ] || fail "$HOME/$path was made"
done

# ---- And it would have, had the launcher let it ------------------------------

# Else the format of what is planted above may be one agy no longer reads.
scripted_run REPLACED-LEAD
got=$(agent_requests REPLACED-LEAD | jq -r .system)
[[ $got == *PLANTED-AGENT* ]] || fail "agy does not run the planted agent: the case above proves nothing"
got=$(ls "$planted_ran")
want=$(printf '%s\n' plugin-hook plugin-server project-hook project-server)
[ "$got" = "$want" ] || fail "agy itself ran only: $got. The cases above prove less"
