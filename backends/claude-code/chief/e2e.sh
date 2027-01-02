# shellcheck shell=bash
# chief end to end, with the real kernel, git, tmux and claude-sessions: a
# launch, a revive, a round, the start of a roadmap item and four refusals, then
# the admin session opened and closed, or refused on macOS, with a fake Claude
# Code as the agent and a fake gh that knows two pull requests. Called with the
# chief to test, ../test-support/bind.sh and the folder that chief opens its
# admin session in; `state`, `state-hook`, claude-sessions, run-id, git, tmux and
# jq on PATH.
set -euo pipefail
chief=$1
# shellcheck disable=SC1090 # an argument
source "$2"
admin_folder=$3

root=$PWD
export HOME=$root/home XDG_STATE_HOME=$root/state XDG_CONFIG_HOME=$root/xdg-config XDG_CACHE_HOME=$root/xdg-cache
export CLAUDE_CONFIG_DIR=$root/config TMUX_TMPDIR=$root/tmux
export GIT_AUTHOR_NAME=t GIT_AUTHOR_EMAIL=t@t GIT_COMMITTER_NAME=t GIT_COMMITTER_EMAIL=t@t
# A chief in a tab of HERDR: its own relay, which finds no tab in tmux.
export AGENT_RELAY=claude-kategory-relay
# What the fake Claude Code records, by session id.
export STARTED=$root/started
mkdir -p "$HOME" "$XDG_STATE_HOME" "$XDG_CONFIG_HOME" "$XDG_CACHE_HOME" "$CLAUDE_CONFIG_DIR/sessions" "$TMUX_TMPDIR" "$STARTED"
fail() {
  echo "chief e2e: $*" >&2
  tail -n +1 "$STARTED"/*/stderr "$root/stderr" >&2 2>/dev/null || true
  exit 1
}

# chief_starts <args> and admin <args>: `chief start` and `chief admin`, as
# chief_runs runs them.
chief_starts() { chief_runs start "$@"; }
admin() { chief_runs admin "$@"; }
# chief_runs <args>: runs chief, setting `out` and `code`.
chief_runs() {
  code=0
  out=$("$chief" "$@" 2>"$root/stderr") || code=$?
}
# eventually <what> <command...>: waits up to 30 s for the command to succeed.
eventually() {
  local what=$1 _
  shift
  for _ in $(seq 1 150); do
    ! "$@" || return 0
    sleep 0.2
  done
  fail "never: $what"
}
dead() {
  local status=0
  claude-sessions alive "$1" >/dev/null 2>&1 || status=$?
  [ "$status" = 1 ]
}
# worktree_is <dir> <branch>: git has <dir> on <branch>, locked by chief.
worktree_is() {
  local record
  record=$(git -C "$main" worktree list --porcelain | awk -v RS= -v first="worktree $1" 'index($0 "\n", first "\n") == 1')
  grep -qx "branch refs/heads/$2" <<<"$record" || fail "$1 is not on $2: $record"
  grep -qx 'locked chief' <<<"$record" || fail "$1 is not locked by chief: $record"
}
launches() {
  state dump "$CHIEF_RUN" | jq -s 'map(select(.type == "launched")) | length'
}
# everything_made: the worktrees, branches, launches and sessions there are.
everything_made() {
  git -C "$main" worktree list --porcelain
  git -C "$main" for-each-ref
  launches
  ls "$STARTED"
}

# Given: a clone the user has not trusted yet, of a GitHub origin that a fake
# ssh serves from a local bare repository.
mkdir -p github/some-org
git init -q --bare -b main github/some-org/some-app.git
cat >ssh <<SSH
#!$BASH
cd "$root/github" && eval "\${!#}"
SSH
chmod +x ssh
export GIT_SSH_COMMAND=$root/ssh GIT_SSH_VARIANT=simple
git init -q -b main repo
git -C repo commit -q --allow-empty -m init
git -C repo remote add origin git@github.com:some-org/some-app.git
git -C repo push -q origin main
main=$(cd repo && pwd -P)

# Given: a gh that shows two open pull requests, a round's by its URL alone: a
# branch's own lookup finds none, so no other run here holds it. The other is a
# roadmap item's draft, whose branch holds main's head already.
pr=https://github.com/some-org/some-app/pull/7
pr_branch=fix/quotes
item_pr=https://github.com/some-org/some-app/pull/8
item_branch=roadmap-escapes
base_sha=$(git -C "$main" rev-parse main)
base_tree=$(git -C "$main" rev-parse 'main^{tree}')
mkdir bin
cat >bin/gh <<GH
#!$BASH
case "\$*" in
  "api graphql "*"query ItemBranch("*)
    echo '{"data":{"repository":{"nameWithOwner":"some-org/some-app","defaultBranchRef":{"name":"main","target":{"oid":"$base_sha","tree":{"oid":"$base_tree"}}},"ref":{"target":{"message":"init","tree":{"oid":"$base_tree"},"parents":{"nodes":[]}}},"pullRequests":{"nodes":[{"number":8,"state":"OPEN","baseRefName":"main","isCrossRepository":false}]}}}}'
    ;;
  "api graphql "*"number=8"*)
    echo '{"data":{"repository":{"pullRequest":{"state":"OPEN","headRefName":"$item_branch","baseRefName":"main","headRepository":{"nameWithOwner":"some-org/some-app"}}}}}'
    ;;
  "api graphql "*)
    echo '{"data":{"repository":{"pullRequest":{"state":"OPEN","headRefName":"$pr_branch","baseRefName":"main","headRepository":{"nameWithOwner":"some-org/some-app"}}}}}'
    ;;
  "api -i --method POST "*" repos/some-org/some-app/merges "*)
    printf 'HTTP/2.0 204 No Content\n\r\n'
    ;;
  "pr view $pr "*)
    echo '{"url":"$pr","baseRefName":"main","baseRefOid":"$base_sha","headRefName":"$pr_branch","isDraft":false,"state":"OPEN"}'
    ;;
  *)
    echo "no pull requests found" >&2
    exit 1
    ;;
esac
GH
chmod +x bin/gh
export PATH=$root/bin:$PATH

# Given: chief's fleet run in a worktree of its own, with a brief and a
# research note registered, their files gone since.
git -C "$main" worktree add -q --detach .claude/worktrees/bridge-chief
cd "$main/.claude/worktrees/bridge-chief"
export STATE_SESSION=11111111-1111-4111-8111-111111111111
printed=$(state init --flow fleet --notes "$root/chief-notes")
CHIEF_RUN=$(run-id <<<"$printed")
[ -n "$CHIEF_RUN" ] || fail "state init named no run"
export CHIEF_RUN
bind_payload "$STATE_SESSION" "$PWD" "$PWD" "$printed" | state-hook bind >/dev/null
# registered <text> <kind>: the <run>:<seq> of a file that held <text>.
registered() {
  local said
  mkdir -p "$root/chief-notes"
  echo "$1" >"$root/chief-notes/$2.md"
  said=$(state artifact "$root/chief-notes/$2.md" --kind "$2" --tier useful)
  rm "$root/chief-notes/$2.md"
  sed -n 's/^artifact \([^ ]*\).*/\1/p' <<<"$said"
}
brief=$(registered "fix the parser, as the note says" notes)
research=$(registered "the parser drops a quote" research)
goal="don't drop the user's quotes; keep the parser small;"

# When: chief starts a new engineer.
new=(new --repo "$main" --base main --role engineer --title "Fix the parser" --brief "$brief" --goal "$goal" --fuel low)
chief_starts "${new[@]}" --branch fix/parser

# Then: it is refused with the clone to trust. The branch and its locked
# worktree are there, but no launch and no session.
worktree=$main/.claude/worktrees/chief-fix-parser
[ "$code" = 2 ] || fail "a start in an untrusted repo exited $code"
grep -qF "start Claude Code once in $main and trust it" "$root/stderr" || fail "a start in an untrusted repo gave another reason"
worktree_is "$worktree" fix/parser
made=$(
  launches
  ls "$STARTED"
)
[ "$out$made" = 0 ] || fail "a start in an untrusted repo launched something: $out $made"

# When: the user trusts the clone, and chief runs the same command again. A
# worktree made anew would lose the file.
jq -n --arg main "$main" '{projects: {($main): {hasTrustDialogAccepted: true}}}' >"$CLAUDE_CONFIG_DIR/.claude.json"
touch "$worktree/from-the-refused-start"
chief_starts "${new[@]}" --branch fix/parser

# Then: one line on stdout names the session, which runs under the id chief
# picked, in the same locked worktree and branch, where no dialog holds it.
[ "$code" = 0 ] || fail "chief start new exited $code"
[[ $out =~ ^'chief: started "Fix the parser", session '([0-9a-f-]{36})", in $worktree"$ ]] || fail "chief start new printed: $out"
first=${BASH_REMATCH[1]}
claude-sessions alive "$first" >/dev/null || fail "session $first does not run"
address=$("$chief" sessions alive "$first" | jq -r .address) || fail "chief sessions alive $first failed"
[[ $address =~ ^uds:/run/[0-9]+\.sock$ ]] || fail "session $first has the address $address"
worktree_is "$worktree" fix/parser
[ -e "$worktree/from-the-refused-start" ] || fail "the worktree was made anew"
launched=$(launches)
[ "$launched" = 1 ] || fail "$launched launches after a refused start and its rerun"
[ "$(<"$STARTED/$first/cwd")" = "$worktree" ] || fail "the agent started in $(<"$STARTED/$first/cwd")"
[[ $(<"$STARTED/$first/args") == *$'--remote-control\nFix the parser\n/engineer Base: main\n'* ]] || fail "the agent got: $(<"$STARTED/$first/args")"
[ "$(<"$STARTED/$first/relay")" = claude-relay ] || fail "the agent relays with $(<"$STARTED/$first/relay")"
jq -e '.remoteDialogSeen and .hasSeenAutoModeOutsideReadPrompt' "$CLAUDE_CONFIG_DIR/.claude.json" >/dev/null ||
  fail "a dialog holds the agent"

# And: its launch was in chief's log before it started.
jq -se --arg session "$first" 'any(.[]; .type == "launched" and any(.data[]; . == $session))' \
  "$STARTED/$first/chief-log" >/dev/null || fail "the session started before its launch was logged"

# And: the prompt's `state init` started a run that session owns, with the
# user's words as its goal.
eventually "session $first binds a run" test -e "$STARTED/$first/bound"
run=$(run-id <"$STARTED/$first/bound")
log=$(state dump "$run")
jq -se --arg session "$first" --arg goal "$goal" \
  '.[0].session_id == $session and any(.[]; .type == "instructed" and .data.text == $goal)' <<<"$log" >/dev/null ||
  fail "the agent's run is not its own, or lost the goal: $log"

# And: from its worktree the agent reads both of chief's artifacts.
read_there() {
  (cd "$worktree" && STATE_SESSION=$first state show "$1")
}
shown=$(read_there "$brief")
[ "$shown" = "fix the parser, as the note says" ] || fail "the agent read the brief as: $shown"
shown=$(read_there "$research")
[ "$shown" = "the parser drops a quote" ] || fail "the agent read the research as: $shown"

# When: the agent dies, its worktree is deleted while locked, and chief
# revives its run.
tmux -L "chief-${first:0:8}" kill-server
eventually "session $first is over" dead "$first"
rm -rf "$worktree"
chief_starts revive "$run" --repo "$main"

# Then: the worktree is made anew on its branch, locked, and a second session
# took the run over, by no launch of chief's.
[ "$code" = 0 ] || fail "chief start revive exited $code"
[[ $out =~ ^'chief: started "Fix the parser", session '([0-9a-f-]{36})", in $worktree"$ ]] || fail "chief start revive printed: $out"
second=${BASH_REMATCH[1]}
[ "$second" != "$first" ] || fail "the revive reused the dead session's id"
eventually "session $second takes the run over" test -e "$STARTED/$second/bound"
worktree_is "$worktree" fix/parser
[ "$(<"$STARTED/$second/cwd")" = "$worktree" ] || fail "the revived agent started in $(<"$STARTED/$second/cwd")"
taken=$(state dump "$run" | jq -rs 'map(select(.type == "session_started")) | last | .session_id')
[ "$taken" = "$second" ] || fail "session $taken has the run, not $second"
launched=$(launches)
[ "$launched" = 1 ] || fail "$launched launches after one launch and one revive"

# When: chief revives it again while that session runs.
before=$(everything_made)
chief_starts revive "$run" --repo "$main"

# Then: it is refused and nothing more starts.
[ "$code" = 2 ] || fail "a second revive exited $code"
grep -qF "session $second still works on this" "$root/stderr" || fail "a second revive gave another reason"
after=$(everything_made)
[ "$out$after" = "$before" ] || fail "a second revive made something: $out $after"

# When: a session that is not chief starts an agent.
STATE_SESSION=22222222-2222-4222-8222-222222222222 chief_starts "${new[@]}" --branch fix/other

# Then: it is refused and nothing is made.
[ "$code" = 2 ] || fail "a caller that is not chief exited $code"
after=$(everything_made)
[ "$out$after" = "$before" ] || fail "a caller that is not chief made something: $out $after"

# Given: the pull request's branch in a worktree chief did not make, its name a
# command to tmux. A shell builtin, as tmux kills a slower one before it writes.
# Its last ; ends a command of tmux's too.
pr_worktree="$main/.claude/worktrees/quotes#(echo >tmux-ran-it);"
git -C "$main" worktree add -q -b "$pr_branch" "$pr_worktree"
git -C "$pr_worktree" push -q origin "$pr_branch"

# When: chief starts a round on it.
round=(round --repo "$main" --pr "$pr" --title "Quotes, again" --brief "$brief" --goal "$goal" --fuel low)
chief_starts "${round[@]}"

# Then: the session starts in that worktree, now locked, as chief's own launch.
[ "$code" = 0 ] || fail "chief start round exited $code"
[[ $out =~ ^'chief: started "Quotes, again", session '([0-9a-f-]{36})", in $pr_worktree"$ ]] || fail "chief start round printed: $out"
third=${BASH_REMATCH[1]}
worktree_is "$pr_worktree" "$pr_branch"
[ "$(<"$STARTED/$third/cwd")" = "$pr_worktree" ] || fail "the round started in $(<"$STARTED/$third/cwd")"
ran=$(find "$root" -name tmux-ran-it)
[ -z "$ran" ] || fail "tmux ran the command in the worktree's name: $ran"
jq -se --arg session "$third" 'any(.[]; .type == "launched" and any(.data[]; . == $session))' \
  "$STARTED/$third/chief-log" >/dev/null || fail "the round started before its launch was logged"

# And: its run is new, in a notes dir of its own, on that pull request, with
# the user's words as its goal.
eventually "session $third binds a run" test -e "$STARTED/$third/bound"
round_run=$(run-id <"$STARTED/$third/bound")
[ "$round_run" != "$run" ] || fail "the round took run $run"
log=$(state dump "$round_run")
jq -se --arg session "$third" --arg goal "$goal" \
  '.[0].session_id == $session and any(.[]; .type == "instructed" and .data.text == $goal)' <<<"$log" >/dev/null ||
  fail "the round's run is not its own, or lost the goal: $log"
grep -qF "$pr" <<<"$log" || fail "the round's run is not on $pr: $log"
round_started=$(jq -s '.[0]' <<<"$log")
grep -qF "${third:0:8}" <<<"$round_started" || fail "the round's notes dir is not its session's own: $log"

# When: chief starts the same round again.
before=$(everything_made)
chief_starts "${round[@]}"

# Then: it is refused and nothing more starts.
[ "$code" = 2 ] || fail "a second round exited $code"
after=$(everything_made)
[ "$out$after" = "$before" ] || fail "a second round made something: $out $after"

tmux -L "chief-${third:0:8}" kill-server
tmux -L "chief-$run" kill-server

# Given: a ready item on chief's roadmap, its draft pull request set.
git -C "$main" push -q origin "main:refs/heads/$item_branch"
state roadmap add escapes --brief "$brief" --role engineer >/dev/null
state roadmap change escapes --pr "$item_pr" >/dev/null

# When: chief runs the start that `state next` prints, its blanks filled.
hub=$(state next)
start_line=$(sed -n 's/^ *chief start //p' <<<"$hub")
start_line=${start_line/<dir>/"$main"}
item_start=()
eval "item_start=(${start_line/<fuel>/low})"
chief_starts "${item_start[@]}"

# Then: the session starts in the locked worktree of the item's branch.
[ "$code" = 0 ] || fail "chief start $start_line exited $code"
item_worktree=$main/.claude/worktrees/chief-$item_branch
[[ $out =~ ^'chief: started "Item escapes", session '([0-9a-f-]{36})", in $item_worktree"$ ]] || fail "chief start item printed: $out"
item_session=${BASH_REMATCH[1]}
worktree_is "$item_worktree" "$item_branch"
[ "$(<"$STARTED/$item_session/cwd")" = "$item_worktree" ] || fail "the item's agent started in $(<"$STARTED/$item_session/cwd")"

# And: its launch and the item's building were in chief's log before it started.
jq -se --arg session "$item_session" \
  'any(.[]; .type == "launched" and any(.data[]; . == $session))
    and any(.[]; .type == "roadmap_item_building" and .data.item == "escapes" and .data.session_id == $session)' \
  "$STARTED/$item_session/chief-log" >/dev/null || fail "the item's agent started before its launch and building were logged"

tmux -L "chief-${item_session:0:8}" kill-server

# admin_notes: how many notes on the admin session chief's log holds.
admin_notes() {
  state dump "$CHIEF_RUN" | grep -c '"admin-session"' || true
}
# instructed <words> [flag...]: the seq of a line of the user in chief's log.
instructed() {
  local words=$1
  shift
  state record instructed permission "$words" "$@" >/dev/null
  state dump "$CHIEF_RUN" | jq -s 'map(select(.type == "instructed")) | last | .seq'
}

# Given: the user trusts the admin folder, asked for a deploy, then said it
# anew in other words.
jq --arg dir "$admin_folder" '.projects[$dir].hasTrustDialogAccepted = true' "$CLAUDE_CONFIG_DIR/.claude.json" >trusting
mv trusting "$CLAUDE_CONFIG_DIR/.claude.json"
stale=$(instructed "deploy it tomorrow")
order=$(instructed "deploy it now; \"all\" of it" --replaces "$stale")

# When: chief opens the admin session on the line that no longer holds.
before=$(everything_made)
admin --order "$stale" "/deploy all"

# Then: it is refused, and nothing is logged or started.
[ "$code" = 2 ] || fail "an admin session on a replaced line exited $code"
grep -qF "no instruction in force" "$root/stderr" || fail "a replaced line gave another reason"
after=$(everything_made)
notes=$(admin_notes)
[ "$out$after$notes" = "${before}0" ] || fail "a replaced line made something: $out $after, $notes notes"

# When: on the one that holds.
admin --order "$order" "/deploy all"

# Then, on macOS: it is refused, nothing is logged or started, and there is none
# to close.
os=$(uname -s)
if [ "$os" = Darwin ]; then
  [ "$code" = 2 ] || fail "an admin session on macOS exited $code"
  grep -qF "does not open on macOS" "$root/stderr" || fail "an admin session on macOS gave another reason"
  after=$(everything_made)
  notes=$(admin_notes)
  [ "$out$after$notes" = "${before}0" ] || fail "an admin session on macOS made something: $out $after, $notes notes"
  exit 0
fi

# Then: the session runs in the admin folder, chief's prompt first and the
# user's words in it, and chief's log named it before it started.
[ "$code" = 0 ] || fail "chief admin exited $code"
[[ $out =~ ^'chief: opened the admin session '([0-9a-f-]{36})" in $admin_folder"$ ]] || fail "chief admin printed: $out"
admin_session=${BASH_REMATCH[1]}
claude-sessions alive "$admin_session" >/dev/null || fail "the admin session does not run"
[ "$(<"$STARTED/$admin_session/cwd")" = "$admin_folder" ] || fail "the admin session started in $(<"$STARTED/$admin_session/cwd")"
[[ $(<"$STARTED/$admin_session/args") == *$'--remote-control\nadmin\n/deploy all \n'*'deploy it now; "all" of it'* ]] ||
  fail "the admin session got: $(<"$STARTED/$admin_session/args")"
grep '"admin-session"' "$STARTED/$admin_session/chief-log" | grep -qF "$admin_session" ||
  fail "the admin session started before it was logged"

# When: chief opens a second one.
before=$(everything_made)
admin --order "$order" "/deploy all"

# Then: it is refused, and nothing is logged or started.
[ "$code" = 2 ] || fail "a second admin session exited $code"
grep -qF "still open in tmux: chief-admin" "$root/stderr" || fail "a second admin session gave another reason"
after=$(everything_made)
notes=$(admin_notes)
[ "$out$after$notes" = "${before}1" ] || fail "a second admin session made something: $out $after, $notes notes"

# When: chief closes it in its turn.
admin --close

# Then: it is refused, and the session runs on.
[ "$code$out" = 2 ] || fail "a close of a busy admin session exited $code: $out"
grep -qF "is not idle but busy" "$root/stderr" || fail "a close of a busy admin session gave another reason"
claude-sessions alive "$admin_session" >/dev/null || fail "a refused close ended the admin session"

# When: its turn is over, and chief closes it.
registered=$(grep -lF "$admin_session" "$CLAUDE_CONFIG_DIR/sessions"/*.json)
jq '.status = "idle"' "$registered" >idle
mv idle "$registered"
admin --close

# Then: it is over, and its close logged.
[ "$code" = 0 ] || fail "chief admin --close exited $code"
[ "$out" = "chief: closed the admin session $admin_session" ] || fail "chief admin --close printed: $out"
# shellcheck disable=SC2310 # a predicate
dead "$admin_session" || fail "the closed admin session still runs"
notes=$(admin_notes)
[ "$notes" = 2 ] || fail "$notes notes after an open and a close"

# When: chief closes it again. Then: none is open, and nothing more is logged.
admin --close
[ "$code$out" = "0chief: no admin session is open" ] || fail "a close with none open exited $code: $out"
notes=$(admin_notes)
[ "$notes" = 2 ] || fail "a close with none open was logged"
