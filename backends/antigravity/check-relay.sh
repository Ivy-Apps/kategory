# shellcheck shell=bash disable=SC2154,SC2016,SC2310,SC2312
# (default.nix sets the inputs, the agents' commands have variables of their own,
# the functions in conditions are predicates, and a turn that could not be built is
# missing from its agent's results.)
# checks.antigravity-relay: a full lead hands over by itself, and a lead that
# stopped too early is woken. The launcher, agy, tmux and `state` are the real
# ones, the model is scripted. Each branch of the two scripts: relay/*.bats.
#
# Inputs, besides the prelude's: $kategory, a launcher whose leads are checked one
# second after they stop, by default.nix's `quickState`. $dead_kategory, the same
# on a config whose hooks never load. $tmux. On PATH: what the prelude needs, and
# `state`.
set -euo pipefail
# shellcheck source=/dev/null # the prelude, default.nix names it
source "$prelude"

home=$HOME/.antigravity-kategory
store=$home/xdg-state
addresses=$store/kategory-antigravity/addresses
# Short: macOS takes 104 bytes for a socket's path.
export TMUX_TMPDIR=$work/tmux
mkdir -p "$TMUX_TMPDIR" "$store"

# One per lead: a worktree holds one unfinished run.
git commit -q --allow-empty -m base
for name in full dead early; do
  git clone -q "$project" "$HOME/$name"
done

# ---- The agents --------------------------------------------------------------

# hands_over <name> <launcher of the new session>: the turns of a lead at its
# context limit, up to the relay. They leave its run and agy's pid in $work.
hands_over() {
  shell_turn "state init --notes $work/$1-notes --goal $1"
  shell_turn "echo \$PPID | tee $work/$1-agy" | jq -c '. + {prompt_tokens: 300000}'
  shell_turn "state record title 'hand it over' && state handover --reviewed --reason context --summary half --next rest"
  # As `state next` says, but for the launcher, else the lead's own.
  shell_turn "relay=\$(state next | rg '^RUN ' | cut -c 5-); rg -o 'resume (\w+)' -r '\$1' <<<\"\$relay\" >$work/$1-run; export KATEGORY_LAUNCHER=$2; eval \"\$relay\""
}
mapfile -t full < <(hands_over full "$kategory")
mapfile -t dead < <(hands_over dead "$dead_kategory")
take_over="state init --resume \$(cat $work/full-run)"

write_script \
  "$(agent FULL-LEAD "${full[@]}" '{"text": "HANDED-OVER"}')" \
  "$(agent DEAD-LEAD "${dead[@]}" '{"text": "STILL-HERE", "after": "The relay failed"}')" \
  "$(agent EARLY-LEAD \
    "$(shell_turn "state init --notes $work/early-notes --goal early")" \
    "$(shell_turn "echo goes-on" | jq -c '. + {after: "WAKE-REMINDER"}')" \
    '{"text": "WOKEN"}')" \
  "$(agent "/engineer resume" "$(shell_turn "$take_over")" '{"text": "TAKEN-OVER"}')"
start_model "$work/script.json"

# ---- Sessions in tmux --------------------------------------------------------

# Each tmux server has one session, both of the same name.
on() {
  local name=$1 command=$2
  shift 2
  "$tmux" -L "$name" "$command" -t "$name" "$@"
}
open() { on "$1" has-session 2>/dev/null; }
shows() { on "$1" capture-pane -p | grep -qF -- "$2"; }
alive() { kill -0 "$1" 2>/dev/null; }

# within <what> <command>...: waits until the command holds.
within() {
  local what=$1 log
  shift
  for _ in $(seq 600); do
    ! "$@" || return 0
    sleep 0.1
  done
  for log in "$store"/antigravity-relay/*.log; do
    [ ! -e "$log" ] || cat "$log" >&2
  done
  tail -n 1 "$work/requests" | jq -c -r '.contents[].parts[] | (.functionResponse.response | .error // .output) // .text // empty' | tail -c 2500 >&2
  fail "not within a minute: $what"
}
not() { ! "$@"; }

# A failed check leaves no session, and no sleeper that waits for it.
trap 'rm -f "$store/wake-hold"
  for socket in "$TMUX_TMPDIR"/*/*; do "$tmux" -S "$socket" kill-server 2>/dev/null || true; done
  kill "$model" 2>/dev/null || true' EXIT

# starts <project> <prompt>: a lead there, as a user in tmux starts it. Sets $pid,
# its supervisor.
starts() {
  cd "$HOME/$1"
  use_key "$kategory"
  # SHELL: tmux runs the relay's end step with it, and a build user may have none.
  as_user SHELL="$BASH" TERM=xterm-256color LANG=C.UTF-8 TMUX_TMPDIR="$TMUX_TMPDIR" \
    "$tmux" -L "$1" -f /dev/null new-session -d -s "$1" -x 200 -y 50 "$kategory" -i "$2"
  pid=$(on "$1" display-message -p '#{pane_pid}')
}
quits() {
  kill -INT "$(on "$1" display-message -p '#{pane_pid}')"
  within "the session $1 ends" not open "$1"
}

# An agy has an address here from its first command until it ends.
one_lead() {
  [ "$(find "$addresses" -type f | wc -l)" = 1 ] || fail "$1: not one lead: $(ls "$addresses")"
}
log_of() { XDG_STATE_HOME=$store state dump "$1" | jq -r .type; }
logged() { log_of "$1" | grep -qx "$2"; }

# ---- A full lead: the new session takes over, the old one ends ----------------

starts full FULL-LEAD
within "the lead's agy writes its pid" test -s "$work/full-agy"
agy_pid=$(<"$work/full-agy")
alive "$agy_pid" || fail "$agy_pid is not the lead's agy"
within "the old session ends" not open full
run=$(<"$work/full-run")
new=antigravity-relay-$run-1
within "the end of the old session is in the run's log" logged "$run" predecessor_ended
gives FULL-LEAD "echo \$PPID | tee $work/full-agy" "Context 300k: hand over now"
gives "/engineer resume" "$take_over" "resumed $run"
! alive "$pid" || fail "the old supervisor still runs"
! alive "$agy_pid" || fail "the old agy still runs"
within "the new session goes on" shows "$new" TAKEN-OVER
one_lead "after the handover"
! grep -F "so the end goes on" "$store/antigravity-relay/$new.log" || fail "the relay did not see the old lead's turn end"
quits "$new"

# ---- The new session has dead hooks: it is closed, the old one stays ----------

before=$(agy_runs "$home/state/log")
starts dead DEAD-LEAD
# The new session's tmux server ends with it, and the end step ran there.
within "the old lead is told" shows dead STILL-HERE
run=$(<"$work/dead-run")
told=$(agent_requests DEAD-LEAD | tail -n 1 | jq -r '.contents[].parts[].text // empty')
[[ $told == *"The relay failed"*"/engineer resume $run"* ]] || fail "the old lead was not given the resume line: $told"
# The old one, and the launcher's four tries.
after=$(agy_runs "$home/state/log")
[ "$((after - before))" = 5 ] || fail "agy ran $((after - before)) times, not 5"
! open "antigravity-relay-$run-1" || fail "the new session is still open"
alive "$pid" || fail "the old supervisor has ended"
! logged "$run" predecessor_ended || fail "the run's log says the old session ended"
no_address() { [ -z "$(find "$addresses" -type f)" ]; }
within "no wake can reach the old lead" no_address
quits dead

# ---- A lead that stopped too early -------------------------------------------

checks() { [ "$(wc -l 2>/dev/null <"$store/wake-checks")" = "$1" ]; }
rm -f "$store/wake-checks"
touch "$store/wake-hold"
starts early EARLY-LEAD
within "the lead stops and its run is checked" checks 1

address=$(find "$addresses" -type f)
one_lead "the lead that stopped"
mode=$(stat -c %a "$address")
[ "$mode" = 600 ] || fail "the address file has mode $mode"
jq -e --arg home "$HOME" --arg path "$address" '
  any(.permissions.deny[]; capture("^read_file\\((?<path>.*)\\)$").path
    | sub("@HOME@"; $home) as $denied | $path | startswith($denied + "/"))' \
  "$config/settings.json" >/dev/null || fail "agents may read $address"

draft="half a thought"
on early send-keys -l "$draft"
within "the draft is on screen" shows early "$draft"
mv "$store/wake-hold" "$store/wake-once"
within "the lead goes on" shows early WOKEN
within "its next stop is checked too" checks 2

shows early "$draft" || fail "the draft is gone"
! grep -qF "$draft" "$work/requests" || fail "the draft was sent"
quits early
[ ! -e "$address" ] || fail "the address outlived agy"
reminders=$(agent_requests EARLY-LEAD | tail -n 1 | jq '[.contents | tostring | scan("WAKE-REMINDER")] | length')
[ "$reminders" = 1 ] || fail "the lead got the reminder $reminders times"
