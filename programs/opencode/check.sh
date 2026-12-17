# shellcheck shell=bash disable=SC2154,SC2310,SC2312 # check.nix sets the inputs, and a masked failure fails the assertion around it
# checks.opencode: runs opencode-kategory ($kategory) offline in a fresh HOME
# and asserts on what OpenCode itself reports - `debug config`, `debug
# agents` - and on one `run --auto` against the scripted model
# ($scripted_model), set up as headless-prelude.sh does:
#
# - every role ($tiers) is a subagent, one that leads a flow ($lead_roles)
#   mode `all`, on its tier's model or its spawner's, and a project's
#   opencode.json is a config source for the lead's model;
# - every skill ($skills) reaches the lead and `serve`'s list the user
#   mentions skills from, and none of the user's ~/.claude,
#   ~/.agents or ~/.config/opencode is read, but the project's .agents/skills
#   is. check-headless.sh asserts a launch with
#   OPENCODE_DISABLE_PROJECT_CONFIG set reads neither it nor .claude/rules;
# - subagent_depth is set, and every instructions path in the store exists;
# - a role that may only read ($read_only_role) gets no tool that runs a
#   shell, edits or spawns, nor the reviewer one that edits, and the lead
#   loads a skill;
# - no agent gets a V2-only tool ($v2_only_tools), Code Mode's execute or a
#   browser tool, and every agent's own rules deny the browser;
# - the plugin loads from the store: a shell gets the user's XDG dirs back,
#   keeps the moved state dir, finds state, ctx and qa-node, and names the
#   root session and the spawner tool;
# - its hooks reach the guards: a session's shell history and model calls
#   reach the wait and context guards, and a project's .claude/rules reach the
#   tool result that touches a file they name, once per session.
#   check-headless-review.sh asserts the kernel's gate on a lead with no run;
# - under a fake of OpenCode's V2 ctx, what no scripted run reaches: the
#   plugin's memory of a running child and of queued context, the children
#   an end and a stop name running, a nested child's real end, a session
#   info read that failed once, a failing adapter, and the spawner's denials, failed creates, research limits,
#   aborted calls and refused ready lists.
set -euo pipefail
# shellcheck source=/dev/null # the prelude, check.nix names it
source "$prelude"
project=$HOME/project
mkdir -p "$project"
cd "$project"

fail() {
  echo "opencode-check: $*" >&2
  exit 1
}

# What the user has and opencode-kategory must not read.
for dir in .claude/skills/leak-claude .agents/skills/leak-agents; do
  mkdir -p "$HOME/$dir"
  printf -- '---\nname: %s\ndescription: must not load\n---\n' "${dir##*/}" >"$HOME/$dir/SKILL.md"
done
mkdir -p "$HOME/.config/opencode/agents"
printf -- '---\ndescription: must not load\nmode: subagent\n---\n' >"$HOME/.config/opencode/agents/leak.md"

# What the project brings and opencode-kategory loads: its skill, listed, and
# its rule for Python files, attached once a tool touches one.
mkdir -p "$project/.agents/skills/repo-skill" "$project/.claude/rules"
printf -- '---\nname: repo-skill\ndescription: the project skill\n---\n' >"$project/.agents/skills/repo-skill/SKILL.md"
printf -- '---\npaths:\n  - "**/*.py"\n---\nRULE-PY\n' >"$project/.claude/rules/py.md"

# The read-only role, in the project's config dir.
project_config=$project/.opencode
mkdir -p "$project_config/agents"
cp "$read_only_role" "$project_config/agents/read-only.md"
printf 'print("x")\n' >"$project/x.py"
echo a >"$project/a.txt"

# One dir the user set and two left to their defaults.
export XDG_CONFIG_HOME=$HOME/user-config
unset XDG_DATA_HOME XDG_CACHE_HOME XDG_STATE_HOME

# The flavor's own config file, among the sources OpenCode read.
config_dir=${plugin%/plugin/kategory.js}
"$kategory" debug config >config.json
jq -e --arg path "$config_dir/opencode.json" '[.[] | select(.path == $path)] | length == 1' config.json >/dev/null ||
  fail "the flavor's opencode.json is not a config source: $(jq -c 'map(.path)' config.json)"
own_config() {
  jq --arg path "$config_dir/opencode.json" ".[] | select(.path == \$path) | .info | $1" config.json
}
own_config '.experimental.subagent_depth >= 3' | grep -qx true || fail "subagent_depth is not set"
# /undo and revert need snapshots: only the review flavor turns them off.
own_config '.snapshots != false' | grep -qx true || fail "snapshots are off"
own_config '.instructions | map(select(startswith("/") | not)) == ["CLAUDE.md"]' | grep -qx true ||
  fail "instructions do not name the project's CLAUDE.md"
own_config '.instructions[] | select(startswith("/"))' | jq -r . >absolute
[ -s absolute ] || fail "instructions name no file in the store"
while read -r file; do
  [ -f "$file" ] || fail "instructions name $file, which does not exist"
done <absolute
[ "$(own_config '.model | "\(.providerID)/\(.model)"' | jq -r .)" = deepseek/deepseek-v4-pro ] ||
  fail "the lead is not on deepseek-v4-pro"

# A project's own opencode.json is a config source too, so it can pick the
# lead's model: OpenCode 2.5.1 reads the config dir as the lowest layer.
own_model=$HOME/own-model
mkdir -p "$own_model"
echo '{"model": "deepseek/deepseek-flash"}' >"$own_model/opencode.json"
(cd "$own_model" && "$kategory" debug config) >own-model.json
jq -e --arg path "$own_model/opencode.json" 'any(.[]; .path == $path)' own-model.json >/dev/null ||
  fail "a project's opencode.json is no config source: $(jq -c 'map(.path)' own-model.json)"

# Each role as OpenCode resolved it.
"$kategory" debug agents >agents.json
model_of_tier() {
  case $1 in
    small | medium) echo deepseek/deepseek-flash ;;
    large) echo deepseek/deepseek-v4-pro ;;
    null) echo inherited ;;
    *) fail "unknown tier $1" ;;
  esac
}
for role in $(jq -r 'keys[]' <<<"$tiers"); do
  jq --arg role "$role" '.[] | select(.id == $role)' agents.json >role.json
  [ -s role.json ] || fail "$role is no agent"
  mode=$(jq -r --arg role "$role" 'if index($role) then "all" else "subagent" end' <<<"$lead_roles")
  jq -e --arg mode "$mode" '.mode == $mode' role.json >/dev/null || fail "$role is not mode $mode"
  want=$(model_of_tier "$(jq -r --arg role "$role" '.[$role]' <<<"$tiers")")
  got=$(jq -r '.model // empty | "\(.providerID)/\(.id)"' role.json)
  [ "${got:-inherited}" = "$want" ] || fail "$role runs on ${got:-inherited}, not $want"
done
jq -e 'all(.[]; .id != "leak")' agents.json >/dev/null || fail "the agent from ~/.config/opencode loaded"

# Every agent's own rules deny the browser. The browser plugin appends its own
# deny of it, which an attached desktop's grant overrides, then refuses a
# call by the rules before those. A rule's action is a glob, the last match
# wins.
browser_plugin='[{action: "browser", resource: "*", effect: "deny"}, {action: "skill", resource: "browser", effect: "deny"}]'
jq -e "all(.[]; .permissions[-2:] == $browser_plugin)" agents.json >/dev/null ||
  fail "the browser plugin no longer ends every agent's rules with its denies: $(jq -c 'map(.permissions[-2:]) | unique' agents.json)"
browser_allowed=$(jq -c '[.[] | select([.permissions[:-2][] | select(.action | gsub("\\*"; ".*") as $glob | "browser" | test("^" + $glob + "$"))]
  | last.effect != "deny") | .id]' agents.json)
[ "$browser_allowed" = "[]" ] || fail "agents whose own rules allow the browser: $browser_allowed"

# One scripted run. The lead loads a skill that leads no flow, so the
# kernel's gate holds none of its spawns (check-headless-review.sh asserts
# that gate), reads a.txt and x.py twice, runs past 300k of context, and
# spawns three workers: an implementer, which probes its shell, reads CI
# twice and reads x.py in its own session, and the read-only role and the
# reviewer, which only answer. A worker whose tier inherits runs on the
# lead's model, so each worker is scripted on both.
# shellcheck disable=SC2016 # expanded by the shell OpenCode runs
probe='printf "%s\n" "$XDG_CONFIG_HOME" "$XDG_DATA_HOME" "$XDG_CACHE_HOME" "$XDG_STATE_HOME" "$STATE_SESSION" "$STATE_SPAWNER"
for program in state ctx qa-node; do command -v "$program" >/dev/null && echo "$program"; done
state dump probe >/dev/null 2>&1 || true'
read_turn() {
  jq -cn --arg path "$project/$1" '{tool: "read", args: {path: $path}}'
}
spawn() {
  jq -cn --arg agent "$1" '{tool: "subagent", args: {description: $agent, prompt: ("SCRIPTED " + $agent), agent: $agent}}'
}
gh_status='gh run view 1'
lead_brief="run the scripted check"
lead_turns=(
  '{"tool": "skill", "args": {"id": "report"}}'
  "$(read_turn a.txt)"
  "$(read_turn x.py)"
  "$(read_turn x.py | jq -c '. + {prompt_tokens: 305000}')"
  "$(read_turn a.txt | jq -c '. + {prompt_tokens: 306000}')"
  "$(read_turn a.txt | jq -c '. + {prompt_tokens: 306000}')"
  "$(spawn implementer)"
  "$(spawn read-only)"
  "$(spawn reviewer)"
  '{"text": "SCRIPTED-DONE"}'
)
implementer_turns=(
  "$(shell_turn "{ $probe; } >$HOME/shell.out")"
  "$(shell_turn "$gh_status")"
  "$(shell_turn "$gh_status")"
  "$(read_turn x.py)"
  '{"text": "probed"}'
)
jq -n --arg lead "$lead_model" --arg worker "$worker_model" --arg brief "$lead_brief" \
  --argjson lead_turns "$(printf '%s\n' "${lead_turns[@]}" | jq -s .)" \
  --argjson implementer_turns "$(printf '%s\n' "${implementer_turns[@]}" | jq -s .)" \
  '{agents: ([{model: $lead, match: $brief, turns: $lead_turns}] + ([$lead, $worker] | map(
    {model: ., match: "SCRIPTED implementer", turns: $implementer_turns},
    {model: ., match: "SCRIPTED", turns: [{text: "answered"}]})))}' >"$work/script.json"
start_model "$work/script.json"
# A flag that adds a V2-only tool, request_secret, for the assertion below to
# see denied. No other one reached a local `run`, its flag on or off.
OPENCODE_FLAGS=env_secrets scripted_run "$kategory" "$lead_brief"
grep -qF SCRIPTED-DONE "$work/run.out" || fail "run did not print the final text: $(tail -c 2000 "$work/run.out")"

# The tool results each agent's last request holds, and its tools.
last_of() {
  jq -sc --arg match "$1" '[.[] | select(.brief | contains($match))] | last' "$work/requests"
}
lead=$(last_of "$lead_brief")
implementer=$(last_of "SCRIPTED implementer")
result() {
  jq -r --argjson n "$2" '.results[$n]' <<<"$1"
}

# Every skill reaches the lead but those its permissions deny it by name,
# the project's too, none of the user's.
skill_ids=$(jq -c '[.system | scan("<id>([^<]+)</id>") | .[0]]' <<<"$lead")
denied=$(jq -c '[.[] | select(.id == "build") | .permissions[] | select(.action == "skill" and .effect == "deny") | .resource]' agents.json)
missing=$(jq -c --argjson want "$skills" --argjson denied "$denied" '$want - . - $denied' <<<"$skill_ids")
[ "$missing" = "[]" ] || fail "skills missing: $missing"
jq -e 'index("leak-claude") == null and index("leak-agents") == null' <<<"$skill_ids" >/dev/null ||
  fail "a skill from ~/.claude or ~/.agents loaded: $skill_ids"
jq -e 'index("repo-skill") != null' <<<"$skill_ids" >/dev/null || fail "the project's .agents/skills skill is not listed"
[[ "$(result "$lead" 0)" == *'<skill_content name="Report">'* ]] || fail "the lead cannot load a skill: $(result "$lead" 0)"

# Every skill the user can invoke, those denied the lead too. OpenCode 2.5.1
# makes no skill a slash command: `serve`'s /api/command lists only its own
# built-ins. The TUI offers each skill as an @-mention, from the list
# /api/skill serves, which fills in once the server has scanned the skills.
"$kategory" serve --port 0 --hostname 127.0.0.1 >serve.log 2>&1 &
server=$!
trap 'kill "$model" "$server" 2>/dev/null || true' EXIT
for _ in $(seq 100); do
  url=$(sed -n 's|^server listening on \(http://[^ ]*\)$|\1|p' serve.log)
  [ -z "$url" ] || break
  sleep 0.1
done
[ -n "$url" ] || fail "serve did not start: $(cat serve.log)"
password=$(sed -n 's/^server password //p' serve.log)
for _ in $(seq 100); do
  curl -sf -u "opencode:$password" "$url/api/skill" >served-skills.json || fail "serve listed no skills: $(cat serve.log)"
  missing=$(jq -c --argjson want "$skills" '$want - [.data[].id]' served-skills.json)
  [ "$missing" != "[]" ] || break
  sleep 0.1
done
[ "$missing" = "[]" ] || fail "skills the user cannot mention: $missing"
kill "$server"

# No agent gets a tool OpenCode 1.19.6 did not offer: those the flavor denies,
# the browser's, Code Mode's execute and opencode_worktree_remove, which the
# plugin removes.
v2_only=$(jq -r '. + ["browser_*", "execute"] | map(gsub("\\*"; ".*")) | "^(" + join("|") + ")$"' <<<"$v2_only_tools")
jq -se --arg v2_only "$v2_only" 'all(.[]; all(.tools[].name; test($v2_only) | not))' "$work/requests" >/dev/null ||
  fail "an agent got a tool OpenCode 1.19.6 did not offer: $(jq -sc --arg v2_only "$v2_only" '[.[].tools[].name | select(test($v2_only))] | unique' "$work/requests")"

# The roles that may not: the read-only one runs no shell, edits and spawns
# nothing, and the reviewer edits nothing.
tools_of() {
  last_of "SCRIPTED $1" | jq -c '[.tools[].name]'
}
jq -e 'index("shell") == null and index("edit") == null and index("write") == null and index("patch") == null
  and index("subagent") == null and index("spawn_agents") == null' <<<"$(tools_of read-only)" >/dev/null ||
  fail "the read-only role may use a tool beyond reading: $(tools_of read-only)"
jq -e 'index("edit") == null and index("write") == null and index("patch") == null' <<<"$(tools_of reviewer)" >/dev/null ||
  fail "the reviewer may edit: $(tools_of reviewer)"

# What a shell sees, and whether `state` writes under the moved state dir.
lead_session=$(kernel_events resume | jq -rs 'map(select(.agent == null) | .session) | first')
printf '%s\n' "$HOME/user-config" "$HOME/.local/share" "$HOME/.cache" "$HOME/.opencode-kategory/state" \
  "$lead_session" spawn_agents state ctx qa-node >want.out
diff want.out "$HOME/shell.out" || fail "a shell sees the XDG dirs, root session, spawner or PATH above"
[ -f "$HOME/.opencode-kategory/state/state/kernel-v2.db" ] || fail "state did not use the moved state dir"
[ ! -e "$HOME/.local/state" ] || fail "something wrote the user's state dir"

# The session's shell history reaches the wait guard: a subagent reads CI once.
[[ "$(result "$implementer" 1)" != *"a subagent never waits on CI"* ]] ||
  fail "a subagent's first CI read was denied: $(result "$implementer" 1)"
[[ "$(result "$implementer" 2)" == *"a subagent never waits on CI"* ]] ||
  fail "a subagent read CI twice: $(result "$implementer" 2)"
# The session's model calls reach the context guard: it speaks as the context
# crosses 300k, not again while it stays past. It counts a call once it
# finishes, which may be after the call's own tool ran: the notice reaches
# that tool's result or the next one's.
told=$(jq -c '[.results[1:6][] | select(test("Context [0-9]+k"))]' <<<"$lead")
jq -e 'length == 1 and (.[0] | contains("Context 305k"))' <<<"$told" >/dev/null ||
  fail "the lead was not told once as it crossed 300k: $told"
# The project's .claude/rules reach the tool result that touches a file they
# name, labelled as OpenCode labels instructions, once per session.
rule_py="Instructions from: $project/.claude/rules/py.md"
[[ "$(result "$lead" 1)" != *RULE-PY* ]] || fail "a rule loaded before a file it names was touched: $(result "$lead" 1)"
[[ "$(result "$lead" 2)" == *"$rule_py"*RULE-PY* ]] || fail "reading x.py loaded no rule: $(result "$lead" 2)"
[[ "$(result "$lead" 3)" != *RULE-PY* ]] || fail "a rule loaded twice in one session: $(result "$lead" 3)"
[[ "$(result "$implementer" 3)" == *RULE-PY* ]] || fail "a new session got no rule: $(result "$implementer" 3)"

# What no scripted run reaches: the plugin under a fake of OpenCode's V2 ctx,
# in OpenCode's own runtime (BUN_BE_BUN makes its binary bun) under the
# wrapper's env, with a stub adapter and a stub `state`. The adapter logs each
# envelope, fails on ses_broken's and on ses_ok's end, denies the reviewer
# `denied`, attaches one rule to each of ses_rules' tool results, and else
# answers the envelope itself as context. `state` prints
# the ready list the fake kernel keeps in $READY_FILE, or fails where it
# holds `fail`. check-headless-review.sh runs the real spawner at its deadline.
fake=$HOME/fake
mkdir -p "$fake"
cd "$fake"
{
  echo "#!$BASH"
  cat <<'EOF'
envelope=$(cat)
printf '%s\n' "$envelope" >>"$ADAPTER_LOG"
case $(jq -r 'if .sessionID == "ses_broken" or .metadata.childID == "ses_ok" then "fail"
  elif .hook == "before" and (.args.prompt // "" | startswith("Reviewer: denied")) then "deny"
  elif .sessionID == "ses_rules" and .hook == "after" then "rule"
  else "echo" end' <<<"$envelope") in
  fail) echo boom >&2 && exit 1 ;;
  deny) echo '{"deny": "not on the ready list"}' ;;
  rule) echo '{"rules": [{"path": ".claude/rules/py.md", "text": "RULE-PY"}]}' ;;
  *) jq -c '{context: tojson}' <<<"$envelope" ;;
esac
EOF
} >adapter
{
  echo "#!$BASH"
  cat <<'EOF'
ready=$(<"$READY_FILE")
[ "$ready" != fail ] || { echo "no run here" >&2 && exit 1; }
echo "$ready"
EOF
} >state
chmod +x adapter state
sed -e "s|^const adapter = .*|const adapter = \"$fake/adapter\";|" \
  -e "s|^const stateCommand = .*|const stateCommand = \"$fake/state\";|" "$plugin" >plugin.mjs
[ "$(grep -cF "\"$fake/" plugin.mjs)" = 2 ] || fail "the stubs did not replace the plugin's adapter and state"
cat >fake.mjs <<'EOF'
import { readFileSync, writeFileSync } from "node:fs";
import { join } from "node:path";
const [plugin, directory] = process.argv.slice(2);
const leadProse = readFileSync(join(process.env.OPENCODE_CONFIG_DIR, "lead.md"), "utf8");
// A root engineer's: the lead's prose its own prompt does not hold.
const engineerProse = readFileSync(join(process.env.OPENCODE_CONFIG_DIR, "lead/engineer.md"), "utf8");

// The sessions OpenCode holds: id -> its info and assistant messages.
const sessions = new Map();
const session = (id, fields = {}) =>
  sessions.set(id, { info: { id, time: { created: Date.now() }, ...fields }, messages: [] });
// The fake kernel: the reviewers still listed, the researchers started, and
// the ready list of the scene the spawner runs in.
const listed = new Set(["ok", "denied", "nostart", "limited"]);
let researchers = 0;
let scene;
const reviewer = (slot) => ({
  role: "reviewer",
  assignment: { kind: "reviewer", id: slot },
  brief: `Reviewer: ${slot}\nthe kernel's brief`,
});
const step = (role, allowed) => ({ role, assignment: null, allowed, brief: `## ${role} ...` });
const scenes = {
  review: () => ({ spawning: "spawner", spawns: [...listed].map(reviewer) }),
  research: () => ({ spawning: "spawner", spawns: [step("researcher", 1 - researchers), step("skeptic", 1)] }),
  // A deadline only so that a call the abort fails to stop still ends.
  aborted: () => ({ spawning: "spawner", deadline: scene.deadline, spawns: [reviewer("stuck")] }),
  lead: () => ({ spawning: "lead", spawns: [] }),
  unready: () => null,
};
const publish = () => {
  const ready = scenes[scene.name]();
  writeFileSync(process.env.READY_FILE, ready === null ? "fail" : JSON.stringify({ version: 1, deadline: null, ...ready }));
};

// The event stream: each event emitted reaches the plugin's subscription.
const pending = [];
let wake = () => undefined;
const emit = (event) => {
  pending.push(event);
  wake();
};
async function* stream() {
  for (;;) {
    while (pending.length > 0) {
      yield pending.shift();
    }
    await new Promise((resolve) => (wake = resolve));
  }
}
// The plugin handles an event in microtasks, all run by the next macrotask.
const settled = () => new Promise((resolve) => setTimeout(resolve, 0));

// The fake client: a reviewer's slot, from its title or brief, picks its
// session id and how its prompt ends. `stuck` aborts the lead's call and
// ends only when interrupted; `limited` fails on its provider's rate limit.
const prompts = [];
// An assistant message as OpenCode 2.5.1 stores one: a finished model call.
const assistant = (id, fields) => ({
  type: "assistant",
  id,
  agent: "reviewer",
  model: { providerID: "p", id: "m" },
  time: { created: 1000, completed: 2000 },
  tokens: { input: 10, output: 5, reasoning: 0, cache: { read: 0, write: 0 } },
  content: [],
  ...fields,
});
const waiting = new Map();
const end = (sessionID, outcome) => {
  sessions.get(sessionID).info.outcome = outcome;
  waiting.get(sessionID)?.();
};
const hooks = {};
const tools = {};
const ctx = {
  location: { directory },
  agent: { list: async () => ({ data: [] }) },
  skill: { transform: async () => ({ dispose: async () => undefined }), list: async () => ({ data: [] }) },
  event: { subscribe: stream },
  tool: {
    transform: async (change) => change({ add: (tool) => (tools[tool.name] = tool), remove: () => undefined }),
    hook: async (name, run) => (hooks[`tool.${name}`] = run),
  },
  shell: { hook: async () => undefined },
  session: {
    hook: async (name, run) => (hooks[`session.${name}`] = run),
    get: async ({ sessionID }) => sessions.get(sessionID).info,
    context: async ({ sessionID }) => sessions.get(sessionID).messages,
    create: async ({ parentID, agent, title }) => {
      const slot = title.match(/^reviewer (\w+) /)?.[1];
      if (slot === "nostart") {
        listed.delete(slot);
        publish();
        throw new Error("no session for nostart");
      }
      researchers += agent === "researcher" ? 1 : 0;
      publish();
      session(`ses_${slot ?? agent}`, { parentID, agent });
      return sessions.get(`ses_${slot ?? agent}`).info;
    },
    prompt: async ({ sessionID, text }) => {
      prompts.push(`${sessionID}: ${text}`);
      const slot = text.match(/^Reviewer: (\w+)/)?.[1];
      listed.delete(slot);
      publish();
      if (slot === "stuck") {
        scene.abort();
        return;
      }
      if (slot === "limited") {
        const error = { type: "provider.rate-limit", message: "slow down" };
        sessions.get(sessionID).messages = [assistant("msg", { tokens: undefined, error })];
        end(sessionID, "failed");
        return;
      }
      const reply = { type: "text", text: `${slot ?? "research"}'s hand-back` };
      sessions.get(sessionID).messages = [assistant("msg", { content: [reply] })];
      end(sessionID, "succeeded");
    },
    wait: ({ sessionID }) =>
      sessions.get(sessionID).info.outcome === undefined
        ? new Promise((resolve) => waiting.set(sessionID, resolve))
        : Promise.resolve(),
    interrupt: async ({ sessionID }) => {
      if (sessions.get(sessionID).info.outcome === undefined) {
        end(sessionID, "interrupted");
      }
    },
  },
};
const { default: kategory } = await import(plugin);
await kategory.setup(ctx);

// The memory: a subagent tool's child runs until its parent's idle finds it
// ended, told once. The context the hooks answer reaches the session's next
// system prompt only, and the lead's prose a root's alone.
const lead = "ses_lead";
session(lead);
// A root that runs as a role leading a flow gets its own lead file.
session("ses_engineer");
session("ses_child", { parentID: lead, agent: "implementer", outcome: "succeeded" });
const system = async (sessionID, agent = "build") => {
  const request = { sessionID, agent, model: { providerID: "p", id: "m" }, system: [] };
  await hooks["session.context"](request);
  return request.system.map(({ text }) =>
    text === leadProse ? "prose" : text === engineerProse ? "engineer prose" : JSON.parse(text),
  );
};
const startChild = (parent, child) =>
  hooks["tool.execute.after"]({
    tool: "subagent",
    sessionID: parent,
    id: `call_${child}`,
    input: {},
    status: "completed",
    result: { content: "started", metadata: { sessionID: child } },
  });
await startChild(lead, "ses_child");
const idle = () => hooks["session.experimental.idle"]({ sessionID: lead, background: [] });
await idle();
await idle();
const leadSystems = [await system(lead), await system(lead)];
const memory = {
  lead: leadSystems.map((notes) => notes.map((note) => note.hook ?? note)),
  ended: leadSystems[0][1].metadata,
  child: (await system("ses_child")).map((note) => note.hook ?? note),
  engineer: (await system("ses_engineer", "engineer")).map((note) => note.hook ?? note),
};

// The children an end and a stop name running. ses_second runs on past
// ses_first's end; ses_third runs in the background only, and ses_elsewhere
// under another session.
session("ses_parent");
session("ses_first", { parentID: "ses_parent", agent: "implementer", outcome: "succeeded" });
session("ses_second", { parentID: "ses_parent", agent: "implementer" });
await startChild("ses_parent", "ses_first");
await startChild("ses_parent", "ses_second");
const job = (sessionID, childSessionID) => ({ kind: "subagent", sessionID, childSessionID });
await hooks["session.experimental.idle"]({
  sessionID: "ses_parent",
  background: [job("ses_parent", "ses_second"), job("ses_parent", "ses_third"), job("ses_other", "ses_elsewhere")],
});
sessions.get("ses_second").info.outcome = "succeeded";
await hooks["session.experimental.idle"]({ sessionID: "ses_parent", background: [] });

// A nested child ends at its real end only. ses_mid stops while its own child
// ses_leaf runs: OpenCode 2.5.1 then tells ses_top a `completed` end whose
// text alone says running, and ses_top's idle finds ses_mid succeeded.
session("ses_top");
session("ses_mid", { parentID: "ses_top", agent: "implementer" });
session("ses_leaf", { parentID: "ses_mid", agent: "implementer" });
await startChild("ses_top", "ses_mid");
await startChild("ses_mid", "ses_leaf");
const told = (sessionID, childID) =>
  emit({ type: "session.synthetic", data: { sessionID, metadata: { source: "subagent", childID, agent: "implementer", state: "completed" } } });
sessions.get("ses_mid").messages = [assistant("msg_early")];
sessions.get("ses_mid").info.outcome = "succeeded";
told("ses_top", "ses_mid");
await settled();
await hooks["session.experimental.idle"]({ sessionID: "ses_top", background: [] });
sessions.get("ses_leaf").info.outcome = "succeeded";
told("ses_mid", "ses_leaf");
await settled();
sessions.get("ses_mid").messages = [assistant("msg_early"), assistant("msg_final")];
told("ses_top", "ses_mid");
await settled();

// A finished child's hand-back reaches its lead's next model request though
// no session.synthetic came: the context hook ends it.
session("ses_waiting");
session("ses_handed", { parentID: "ses_waiting", agent: "implementer" });
await startChild("ses_waiting", "ses_handed");
sessions.get("ses_handed").info.outcome = "succeeded";
const handBack = (await system("ses_waiting")).map((note) => note.hook ?? note);
// Two model requests, then a stop: each finished child is told ended once.
// ses_early ends before the first request, ses_late after the second.
session("ses_busy");
session("ses_early", { parentID: "ses_busy", agent: "implementer", outcome: "succeeded" });
session("ses_late", { parentID: "ses_busy", agent: "implementer" });
await startChild("ses_busy", "ses_early");
await startChild("ses_busy", "ses_late");
await system("ses_busy");
await system("ses_busy");
sessions.get("ses_late").info.outcome = "succeeded";
await hooks["session.experimental.idle"]({ sessionID: "ses_busy", background: [] });

// A session whose info failed to load once loads on the next call.
const flaky = { tool: "read", sessionID: "ses_flaky", agent: "build", id: "call_flaky", input: {} };
const flakyCalls = [];
for (const add of [() => undefined, () => session("ses_flaky")]) {
  add();
  flakyCalls.push(
    await hooks["tool.execute.before"](flaky).then(
      () => "ran",
      () => "threw",
    ),
  );
}

// A failing adapter lets the call go on, with a note saying so.
session("ses_broken");
const call = { tool: "shell", sessionID: "ses_broken", agent: "build", id: "call_broken", input: { command: "ls" } };
await hooks["tool.execute.before"](call);
const after = { ...call, status: "completed", result: { content: "ran" } };
await hooks["tool.execute.after"](after);
const broken = after.result.content.map(({ text }) => text);

// A rule reaches a session's tool result once, and again after a compaction
// dropped the results holding it.
session("ses_rules");
const read = async (id) => {
  const done = { tool: "read", sessionID: "ses_rules", agent: "build", id, input: {}, status: "completed", result: { content: "read" } };
  await hooks["tool.execute.after"](done);
  const { content } = done.result;
  return typeof content === "string" ? [content] : content.map(({ text }) => text);
};
const rules = [await read("call_r1"), await read("call_r2")];
emit({ type: "session.compaction.ended", data: { sessionID: "ses_rules" } });
await settled();
rules.push(await read("call_r3"));

// A stop after a compaction still sends the messages it dropped from
// context(), each once: msg_3 outlives the second compaction.
session("ses_compacted");
const compactedSession = sessions.get("ses_compacted");
const compactThenIdle = async (before, after) => {
  compactedSession.messages = before.map((id) => assistant(id));
  await hooks["session.compaction"]({ sessionID: "ses_compacted" });
  compactedSession.messages = after.map((id) => assistant(id));
  await hooks["session.experimental.idle"]({ sessionID: "ses_compacted", background: [] });
};
await compactThenIdle(["msg_1", "msg_2"], ["msg_3"]);
await compactThenIdle(["msg_3", "msg_4"], ["msg_5"]);

// The spawner, one call per scene.
const spawn = async (name, agents) => {
  const controller = new AbortController();
  scene = { name, abort: () => controller.abort(), deadline: new Date(Date.now() + 5000).toISOString() };
  publish();
  const started = Date.now();
  try {
    const { content } = await tools.spawn_agents.execute(agents === undefined ? {} : { agents }, {
      sessionID: lead,
      signal: controller.signal,
    });
    return { result: content, seconds: (Date.now() - started) / 1000 };
  } catch (error) {
    return { result: `threw: ${error.message}` };
  }
};
const topics = ["topic A", "topic B"].map((prompt) => ({ role: "researcher", prompt }));
console.log(
  JSON.stringify({
    memory,
    handBack,
    broken,
    rules,
    flakyCalls,
    review: await spawn("review"),
    research: await spawn("research", topics),
    aborted: await spawn("aborted"),
    lead: await spawn("lead"),
    unready: await spawn("unready", topics),
    prompts,
  }),
);
EOF
ADAPTER_LOG=$fake/adapter.log READY_FILE=$fake/ready.json BUN_BE_BUN=1 "$kategory" fake.mjs "$fake/plugin.mjs" "$project" \
  >fake.out 2>&1 || fail "the plugin did not run under the fake ctx: $(cat fake.out)"
faked() {
  jq -e "$1" fake.out >/dev/null || fail "$2: $(jq -c "$3" fake.out)"
}
faked '.memory == {lead: [["prose", "ended", "idle", "idle", "message"], ["prose"]],
  ended: {source: "subagent", childID: "ses_child", agent: "implementer", state: "completed"}, child: ["message"],
  engineer: ["engineer prose", "message"]}' \
  "the plugin forgot a running child, told its end twice, lost queued context, put the lead's prose in a child or gave a root engineer other than its own lead file" .memory
faked '.broken[0] == "ran" and (.broken[1:] | length == 2 and all(contains("agent-hook-opencode failed, so no hook judged this: boom")))' \
  "a failing adapter stopped the call or left no note" .broken
faked '.rules == [["read", "RULE-PY"], ["read"], ["read", "RULE-PY"]]' \
  "a rule did not reach a session's tool result once, and again after a compaction" .rules
# At review the spawner starts every listed slot: a denied one never runs, a
# session that is never created is told as a failed attempt under an id of
# its own, a child that fails is told with its own error, and the adapter's
# failure on an end reaches the result.
for part in '<task id=\"ses_ok\" state=\"completed\">\nok'"'"'s hand-back' \
  'Denied: reviewer denied: not on the ready list' \
  'session.create failed: no session for nostart' \
  '<task id=\"ses_limited\" state=\"error\">\nslow down' \
  'agent-hook-opencode failed, so no hook judged this: boom'; do
  faked ".review.result | contains(\"$part\")" "the review's result lacks $part" .review.result
done
jq -se '[.[] | select(.sessionID == "ses_compacted") | [.hook, (.messages[].id)]]
  == [["idle", "msg_1", "msg_2", "msg_3"], ["idle", "msg_1", "msg_2", "msg_3", "msg_4", "msg_5"]]' \
  adapter.log >/dev/null || fail "a stop after a compaction lost or repeated a message: $(jq -sc 'map(select(.sessionID == "ses_compacted") | [.hook, .messages[].id])' adapter.log)"
# An end names its parent's children the plugin saw start and still running,
# never itself; a stop names its own background children, as OpenCode lists
# them.
jq -se '[.[] | select(.sessionID == "ses_parent" and (.hook == "ended" or .hook == "idle")) | [.hook, .running]]
  == [["ended", ["ses_second"]], ["idle", ["ses_second", "ses_third"]], ["ended", []], ["idle", []]]' \
  adapter.log >/dev/null || fail "an end or a stop named the wrong children running: $(jq -sc 'map(select(.sessionID == "ses_parent") | [.hook, .running])' adapter.log)"
# A nested child is told ended once, at its real end, with its final messages.
jq -se '[.[] | select(.metadata.childID == "ses_mid") | [.sessionID, [.messages[].id]]] == [["ses_top", ["msg_early", "msg_final"]]]' \
  adapter.log >/dev/null || fail "a nested child was told ended before its real end: $(jq -sc 'map(select(.metadata.childID == "ses_mid") | [.sessionID, [.messages[].id]])' adapter.log)"
# A finished child is told ended before its lead's next model request, with
# no session.synthetic, and once however many requests and stops see it.
faked '.handBack == ["prose", "message", "ended"]' \
  "a finished child's hand-back missed its lead's next model request" .handBack
jq -se '[.[] | select(.hook == "ended" and (.sessionID == "ses_waiting" or .sessionID == "ses_busy")) | .metadata.childID]
  == ["ses_handed", "ses_early", "ses_late"]' \
  adapter.log >/dev/null || fail "a finished child was not told ended exactly once: $(jq -sc 'map(select(.hook == "ended") | [.sessionID, .metadata.childID])' adapter.log)"
faked '.flakyCalls == ["threw", "ran"]' "a session whose info failed to load once never loaded" .flakyCalls
jq -se '[.[] | select((.callID // .sessionID) | startswith("unstarted_")) | .hook] == ["before", "after", "failed"]' \
  adapter.log >/dev/null || fail "a child never created was not told as a failed attempt: $(jq -sc 'map(.hook)' adapter.log)"
jq -se '[.[] | select(.sessionID == "ses_limited" and .hook == "failed") | .error.type] == ["provider.rate-limit"]' \
  adapter.log >/dev/null || fail "a failed child's own error did not reach its failed envelope: $(jq -sc 'map(select(.sessionID == "ses_limited"))' adapter.log)"
# At a research step the lead's agents of its role start, as many as it
# allows, on its brief and their topic; the rest are reported with the roles
# it still takes.
faked '.research.result | contains("Not started: researcher, agent 2: the ready list allowed no more of it. It allows: skeptic.")' \
  "the research step did not report the agent it refused" .research.result
# Sorted: the review's children start at once.
faked '(.prompts | sort) == ["ses_limited: Reviewer: limited\nthe kernel'"'"'s brief", "ses_ok: Reviewer: ok\nthe kernel'"'"'s brief",
  "ses_researcher: ## researcher ...\n\ntopic A", "ses_stuck: Reviewer: stuck\nthe kernel'"'"'s brief"]' \
  "a child was prompted that should not be, or on the wrong brief" .prompts
# The lead's call aborted: its child is interrupted and its end told, at once.
faked '(.aborted.result | contains("<task id=\"ses_stuck\" state=\"error\">\nthe spawner stopped the child")) and .aborted.seconds < 1' \
  "an aborted call left its child running" .aborted
# A run whose lead spawns, or a ready list that fails: nothing starts and the
# call says why.
faked '.lead.result | contains("use the subagent tool")' "the spawner started agents in a run whose lead spawns" .lead
faked '.unready.result == "threw: state next --json failed: no run here"' "a failed ready list was not reported alone" .unready

echo "opencode-check: all good"
