// opencode-kategory's plugin, for OpenCode 2.5.1's V2 plugin API: plain
// JavaScript importing only Node builtins, which Bun resolves with nothing
// installed, so OpenCode loads it from the read-only config dir. Its default
// export is the plugin, `{id, setup}`.
//
// The one plugin the harness ships. It does five things.
//
// The shell's environment: the wrapper (launch.sh) moved XDG_CONFIG_HOME,
// XDG_DATA_HOME and XDG_CACHE_HOME away from the user's for OpenCode itself,
// and saved the user's own as one JSON object in the variable below. Every
// shell OpenCode runs gets them back, so gh and git read the user's config.
// XDG_STATE_HOME stays moved: `state` keeps OpenCode's own run store.
// STATE_SPAWNER names the spawner tool below, so the lead's `state init`
// records that this harness has one. STATE_SESSION, the root session the
// kernel stamps records with, comes from the adapter's answer to each shell
// call: OpenCode tells the shell's environment hook no session.
//
// The lead's instructions: a root session's system prompt gets them, a
// subagent's never. opencode.json's instructions would reach every session.
// A root running as a role that leads a flow gets only the part its role's
// prompt lacks, so it reads each part once.
//
// The skills: OpenCode loads the user's own from ~/.agents, with no switch to
// stop it. The plugin removes them; the project's .agents/skills still load.
// It removes one tool too, opencode_worktree_remove, as said where it does.
//
// The profile's hooks: each OpenCode hook below runs agent-hook-opencode
// (hooks/opencode_adapter.py) with one envelope on stdin, and does what it
// answers: a deny fails the tool call with its reason, a rewrite sets the
// call's input, context reaches the model in the tool's result or, for the
// session's events, in the next request's system prompt. An after answer also
// carries the project's .claude/rules the call loads: each reaches the tool's
// result once per session, and again after a compaction. The adapter owns
// every mapping to the neutral contract, the usage rows' too: at each stop,
// the lead's idle and a child's end, the plugin sends the session's assistant
// messages, each one model call: those OpenCode holds (ctx.session.context())
// and those a compaction dropped from it, which the plugin keeps. This file
// keeps only what an envelope needs from earlier calls: each session's agent,
// newest model and shell commands, whether it has started, the children
// running, the context waiting for its place, the rules each session's
// context holds and its messages from before its last compaction.
//
// The spawner tool: in a run whose spawns the spawner starts, it starts what
// the kernel's ready list (`state next --json`) holds, all at once, and asks
// again as each child ends. Each child's start and end go through the adapter
// as the subagent tool's envelopes would, marked as the spawner's, so the
// kernel records them as it records a subagent's.
//
// The adapter runs with the user's XDG dirs as a shell gets them and
// XDG_STATE_HOME moved, so the hooks' `state` shares the shells' run store.
// One that fails lets the call go on, with a note saying so. It runs as its
// own process, awaited, so hooks of concurrent sessions do not queue behind
// each other.
//
// Known gaps in the hooks and usage rows, as docs/KATEGORY.md lists them (its
// skills and rules gaps are there too):
// - No agent can stop another: OpenCode has no such tool.
// - No agent continues another: a reviewer's resume gets a fresh successor.
//   A `subagent` call with a `sessionID` continues one, but its hooks are
//   unprobed.
// - A child starts at its first model request and stops when its end reaches
//   its parent: close to Claude Code's SubagentStart and Stop, not the same.
// - The context guard counts only finished model calls: OpenCode counts a
//   message's tokens once it completes.
// - A tool call that fails gets no after-hooks, as no afterTool follows one.
// - `opencode debug agent --tool` runs no tool hook.
// - A subagent from an earlier OpenCode run, resumed by its session id, counts
//   as a lead.
// - No transcript: OpenCode writes no transcript file.
// - No launch_dir: a run has no origin. OpenCode never relays.
// - No response_model: a message's model is the one OpenCode asked for.
// - No sessionEnded: OpenCode 2.5.1 has no event when a session ends.
// - No promptExpansion: OpenCode 2.5.1 has no hook for a typed command.
// - toolDenied only for our own hooks' denials: OpenCode has no hook for its
//   own.
// - A headless lead's agentError may be lost: a failure comes only as
//   session.execution.failed, an event no hook waits for, and `run` exits
//   about 25 ms later, often before the event loop below hands it on.
// - No retry waits: an agentStop's waits is always empty.
// - The lead keeps the agent its first request ran as: a TUI switch to another
//   agent later is not seen.
// - No hold: same-role siblings do not wait for the first one's prompt cache.
// - A session resumed by a new OpenCode process gets its rules again.
// - A usage row has no effort: OpenCode does not report it.
// - Title and compaction requests store no row: a plugin sees only their sum.
// - A request that fails stores no row: OpenCode reports no tokens for it.
// - A lead that is killed or fails never goes idle: its usage rows are lost.
// - A subagent that fails stores no rows, even for its calls that succeeded:
//   its agentError carries no requests (issue #109).
// - A plugin reload between a compaction and the next stop loses the rows of
//   the messages it dropped since the stop before: only memory held them.
import { spawn } from "node:child_process";
import { randomUUID } from "node:crypto";
import { readFileSync } from "node:fs";
import { join } from "node:path";

// Parsed once, at load: the wrapper always sets it, so a missing or broken
// value is a bug and fails the load.
const userXdg = JSON.parse(process.env["@userXdgVar@"]);

// Read once, at load, from the config dir the wrapper always names.
const configFile = (file) =>
  readFileSync(join(process.env.OPENCODE_CONFIG_DIR, file), "utf8");
const leadProse = configFile("@leadFile@");
// A root running as a role that leads a flow: the lead's prose its own
// prompt does not already hold, by role.
const roleLeadProse = new Map(
  Object.entries(JSON.parse(readFileSync("@roleLeadFiles@", "utf8"))).map(
    ([role, file]) => [role, configFile(file)],
  ),
);

// Where OpenCode finds the user's own skills, which the plugin removes.
const userSkills = `${join(process.env.HOME, ".agents")}/`;

const adapter = "@hookAdapter@";
const adapterArgs = ["@hookTools@", "@hookManifest@"];

// The kernel's CLI, from PATH as a shell finds it.
const stateCommand = "state";

// The spawner tool's name, from codegen/tools.nix.
const spawner = "@spawner@";

// The subagent tool's id, from codegen/tools.nix: the spawner's children's
// envelopes name it, as the subagent tool's own would.
const taskTool = "@taskTool@";

// The tool ids whose `command` is a shell command, from codegen/tools.nix.
const shellTools = new Set("@shellTools@".split(" "));

// The shell commands an envelope carries: enough for the wait guard, which
// looks back at the last few.
const historyLength = 50;

// An interrupt sent before the child's prompt began stops nothing, so a
// stopped child is interrupted again this often until its prompt ends.
const interruptRepeatMs = 1000;

// When this process loaded the plugin: a session created since is new, an
// older one resumed.
const loadedAt = Date.now();

// A session's outcome as a child's end state, the subagent tool's names.
const endStates = {
  succeeded: "completed",
  failed: "error",
  interrupted: "cancelled",
};

export default {
  id: "kategory",
  setup: async (ctx) => {
    const { directory } = ctx.location;
    // id -> the promise of its SessionInfo, read once: a session's parent and
    // creation time never change. A failed read is dropped, so the next call
    // reads again.
    const infos = new Map();
    // id -> the agent its first request or tool call ran as.
    const agents = new Map();
    // id -> the ModelRef of its newest request.
    const models = new Map();
    // The sessions whose first request this process saw.
    const started = new Set();
    // id -> its shell commands, oldest first, as the agent wrote them.
    const commands = new Map();
    // child -> its parent, for each child running: the subagent tool's from
    // its start to its end, the spawner's while it waits on it.
    const running = new Map();
    // The spawner's children: it tells their ends and failures itself.
    const spawned = new Set();
    // callID -> a before-hook's context, for the call's result.
    const held = new Map();
    // id -> context for the session's next system prompt.
    const queued = new Map();
    // id -> the paths of the project's .claude/rules its context holds.
    const loadedRules = new Map();
    // id -> its assistant messages from before its last compaction, oldest
    // first: context() no longer holds them. Lost if the plugin reloads.
    const compacted = new Map();
    // Each agent's configured model, read once, at the first call that needs
    // it: OpenCode has loaded its agents by then.
    let agentModelsRead;
    const agentModels = () => {
      agentModelsRead ??= ctx.agent
        .list()
        .then(({ data }) =>
          Object.fromEntries(
            data
              .filter((agent) => agent.model !== undefined)
              .map((agent) => [agent.id, agent.model]),
          ),
        );
      return agentModelsRead;
    };

    const info = (sessionID) => {
      const known = infos.get(sessionID) ?? read(sessionID);
      infos.set(sessionID, known);
      return known;
    };
    const read = (sessionID) => {
      const reading = ctx.session.get({ sessionID });
      reading.catch(() => {
        if (infos.get(sessionID) === reading) {
          infos.delete(sessionID);
        }
      });
      return reading;
    };
    // A session's root, the lead's: found through each parent.
    const rootOf = async (sessionID) => {
      const { parentID } = await info(sessionID);
      return parentID === undefined ? sessionID : rootOf(parentID);
    };
    const remember = (sessionID, agent) => {
      if (!agents.has(sessionID)) {
        agents.set(sessionID, agent);
      }
    };
    const envelope = async (sessionID, hook, fields) => ({
      hook,
      sessionID,
      rootID: await rootOf(sessionID),
      agent: agents.get(sessionID) ?? null,
      directory,
      ...fields,
    });
    const ask = async (sessionID, hook, fields) =>
      answer(await envelope(sessionID, hook, fields));
    const queue = (sessionID, context) => {
      if (context !== undefined) {
        queued.set(sessionID, [...(queued.get(sessionID) ?? []), context]);
      }
    };
    const runningUnder = (parent) =>
      [...running].filter(([, of]) => of === parent).map(([child]) => child);
    // The session's assistant messages, oldest first, as the adapter reads
    // them: each finished one is a model call. A failed child's last one
    // carries its error, which outcomeOf hands on. context() holds only what
    // follows the last compaction, so the ones before it come from memory.
    const assistantMessages = async (sessionID) =>
      newestOf(
        compacted.get(sessionID) ?? [],
        await contextMessages(sessionID),
      );
    const contextMessages = async (sessionID) =>
      (await ctx.session.context({ sessionID }))
        .filter((message) => message.type === "assistant")
        .map(({ id, time, model, tokens, content, error }) => ({
          id,
          time,
          model,
          tokens,
          content,
          error,
        }));
    // The texts of the rules an after answer carries that the session's
    // context does not hold yet, now marked as held.
    const freshRules = (sessionID, rules) => {
      const loaded = loadedRules.get(sessionID) ?? new Set();
      loadedRules.set(sessionID, loaded);
      const fresh = rules.filter((rule) => !loaded.has(rule.path));
      for (const rule of fresh) {
        loaded.add(rule.path);
      }
      return fresh.map((rule) => rule.text);
    };

    // A child's end told its parent, as session.synthetic's metadata tells
    // it. The children still running are read before `messages` settles.
    const askEnded = async (parent, { childID, agent, state }, messages) =>
      ask(parent, "ended", {
        metadata: { source: "subagent", childID, agent, state },
        running: runningUnder(parent),
        messages: await messages,
      });
    // A child of the subagent tool ended: told its parent once, whichever of
    // its notice and its parent's idle sees it first. A child that stops
    // while a child of its own runs has not ended: OpenCode 2.5.1 still sends
    // its notice, `completed` but for the text, and its outcome is set. Its
    // own child's end resumes it, and its next stop is its end.
    const endChild = async (parent, end) => {
      if (
        runningUnder(end.childID).length > 0 ||
        !running.delete(end.childID)
      ) {
        return;
      }
      const said = await askEnded(parent, end, assistantMessages(end.childID));
      queue(parent, said.context);
    };
    // A child no longer running at its parent's idle or model request whose
    // notice has not reached the plugin yet: events lag the hooks, and `run` may exit first.
    const endFinished = async (parent, childID) => {
      const { agent, outcome } = await ctx.session.get({ sessionID: childID });
      const state = endStates[outcome];
      if (state !== undefined) {
        await endChild(parent, { childID, agent: agent ?? null, state });
      }
    };
    // Each finished child of the subagent tool under `parent`, but those in
    // `live`, which the caller knows still run.
    const endFinishedUnder = (parent, live) =>
      Promise.all(
        runningUnder(parent)
          .filter((child) => !spawned.has(child) && !live.includes(child))
          .map((child) => endFinished(parent, child)),
      );

    // Transforms run in the order they were registered, and OpenCode registers
    // the one adding the user's skills after every plugin's. So each catalog
    // change that still lists one registers this transform again, last, and
    // drops the earlier one. It stays last: a rescan only reloads.
    const dropUserSkills = (skills) => {
      for (const skill of skills.list()) {
        if (skill.path.startsWith(userSkills)) {
          skills.remove(skill.id);
        }
      }
    };
    let skillTransform = await ctx.skill.transform(dropUserSkills);
    const keepSkillTransformLast = async () => {
      const { data } = await ctx.skill.list();
      if (data.some((skill) => skill.path.startsWith(userSkills))) {
        const earlier = skillTransform;
        skillTransform = await ctx.skill.transform(dropUserSkills);
        await earlier.dispose();
      }
    };

    const onEvent = async (event) => {
      switch (event.type) {
        case "skill.updated":
          await keepSkillTransformLast();
          break;
        case "session.synthetic": {
          const { sessionID, metadata } = event.data;
          if (
            metadata?.source === "subagent" &&
            metadata.state !== "running" &&
            !spawned.has(metadata.childID)
          ) {
            await endChild(sessionID, metadata);
          }
          break;
        }
        case "session.execution.failed": {
          const { sessionID, error } = event.data;
          if (!spawned.has(sessionID)) {
            queue(
              sessionID,
              (await ask(sessionID, "failed", { error })).context,
            );
          }
          break;
        }
        case "session.compaction.ended":
          // The compaction dropped the tool results holding its rules: the
          // next file a rule names loads it again, as Claude Code does.
          loadedRules.delete(event.data.sessionID);
          break;
      }
    };
    // Detached: setup must return. The stream starts at its first read, so
    // nothing published after setup is missed; one event's failure is logged
    // and the next still runs, as no caller awaits this loop.
    const events = ctx.event.subscribe({
      types: [
        "skill.updated",
        "session.synthetic",
        "session.execution.failed",
        "session.compaction.ended",
      ],
    });
    void (async () => {
      for await (const event of events) {
        await onEvent(event).catch((error) =>
          console.error(`kategory: ${event.type}: ${error.message}`),
        );
      }
    })().catch((error) =>
      console.error(`kategory: the event loop ended: ${error.message}`),
    );

    // The ready list for the lead's run, as `state next --json` prints it.
    const readyList = async (lead) => {
      const ran = await run(stateCommand, ["next", "--json"], {
        cwd: directory,
        env: {
          ...process.env,
          ...userXdg,
          STATE_SESSION: await rootOf(lead),
          STATE_SPAWNER: spawner,
        },
      });
      if (ran.status !== 0) {
        throw new Error(
          `state next --json failed: ${ran.why.trim() || ran.stdout.trim()}`,
        );
      }
      return readyOf(JSON.parse(ran.stdout));
    };

    // The spawner: asks what may start, starts all of it, and asks again as
    // each child ends, until nothing more may start and no child runs. A lead
    // whose call is stopped gets every child stopped and awaited first.
    const spawnAll = async (wanted, signal, lead) => {
      const children = new Map();
      // Assignments never offered again in this call: the kernel refused
      // them, or their start broke the spawner, which the kernel may not have
      // heard.
      const refused = new Set();
      const stops = new Set();
      const stopAll = () => stops.forEach((stop) => stop());
      const ended = [];
      let left = wanted;
      // The roles the newest ready list lets the lead name.
      let open = [];
      let failure;
      signal.addEventListener("abort", stopAll, { once: true });
      try {
        while (!signal.aborted) {
          // A child may end while the kernel is asked: the list then predates
          // its end and may still hold it. So what ran when the list was
          // asked for stays busy, and a child's end during the ask asks again.
          const busy = new Set([...children.keys(), ...refused]);
          const asked = ended.length;
          const ready = await readyList(lead);
          if (ready.spawning === "lead") {
            throw new Error(
              "state next --json says this run's lead spawns its own agents: use the subagent tool",
            );
          }
          const now = startsOf(ready.spawns, left, busy);
          left = now.left;
          open = openRolesOf(ready.spawns);
          for (const start of now.starts) {
            const end = (outcome) => {
              children.delete(start.key);
              switch (outcome.kind) {
                case "denied":
                case "broken":
                  refused.add(start.key);
                  break;
                case "ended":
                  break;
              }
              ended.push([start, outcome]);
            };
            children.set(
              start.key,
              runChild(lead, start, ready.deadline, signal, stops).then(
                end,
                (error) => end({ kind: "broken", why: error.message }),
              ),
            );
          }
          if (ended.length === asked) {
            if (children.size === 0) {
              break;
            }
            await Promise.race(children.values());
          }
        }
      } catch (error) {
        failure = error.message;
        stopAll();
      } finally {
        await Promise.all(children.values());
        signal.removeEventListener("abort", stopAll);
      }
      if (failure !== undefined) {
        // The children that ended, then the failure: the lead's agents left
        // were never asked about, so no line says the ready list refused them.
        const report = ended.length > 0 ? [reportOf(ended, [], [])] : [];
        throw new Error([...report, failure].join("\n\n"));
      }
      return reportOf(ended, left, open);
    };

    // One child: created, its start told the hooks (and dropped if denied),
    // prompted, waited on, and its end told them whatever came of it. Its
    // envelopes carry its own session id as their call: one per attempt, so a
    // respawn is a new span. A child whose session was never created still
    // has its start and its failure told, under an id of its own: the kernel
    // counts it a failed attempt, so its ready list bounds the retries.
    const runChild = async (lead, start, deadline, signal, stops) => {
      // As the subagent tool does: the role's own model, else its spawner's.
      const configured = (await agentModels())[start.role];
      const model = models.get(lead);
      const created = await ctx.session
        .create({
          parentID: lead,
          agent: start.role,
          title: `${start.description} (@${start.role} subagent)`,
          ...(configured === undefined && model !== undefined ? { model } : {}),
        })
        .then(
          (session) => ({ kind: "created", session }),
          (error) => ({ kind: "failed", why: error.message }),
        );
      const child =
        created.kind === "created"
          ? created.session.id
          : `unstarted_${randomUUID()}`;
      infos.set(
        child,
        Promise.resolve(
          created.kind === "created" ? created.session : { parentID: lead },
        ),
      );
      agents.set(child, start.role);
      spawned.add(child);
      const args = {
        agent: start.role,
        prompt: start.brief,
        description: start.description,
      };
      const call = { tool: taskTool, callID: child, origin: "spawner" };
      const before = await ask(lead, "before", {
        ...call,
        args,
        history: [],
        model: model ?? null,
        agentModels: await agentModels(),
      });
      if (before.deny !== undefined) {
        return { kind: "denied", child, why: before.deny };
      }
      const sent = before.args ?? args;
      const after = await ask(lead, "after", {
        ...call,
        args: sent,
        status: "completed",
        result: {
          content: [{ type: "text", text: "started" }],
          metadata: { sessionID: child, status: "running" },
        },
        messages: await assistantMessages(lead),
      });
      running.set(child, lead);
      let result = failed("the spawner failed before the child ended");
      try {
        result =
          created.kind === "created"
            ? await prompted(child, sent.prompt, deadline, signal, stops)
            : failed(`session.create failed: ${created.why}`);
      } finally {
        running.delete(child);
        const told =
          result.state === "error"
            ? await ask(child, "failed", { error: result.error })
            : await askEnded(
                lead,
                { childID: child, agent: start.role, state: result.state },
                result.messages,
              );
        result = {
          ...result,
          notes: [before.context, after.context, told.context],
        };
      }
      return { kind: "ended", child, result };
    };

    // The child's prompt to its end, stopped at the deadline or when stopAll
    // runs: a stopped child fails, its error naming the deadline when that
    // stopped it.
    const prompted = async (child, text, deadline, signal, stops) => {
      let repeat;
      let late = false;
      const interrupt = () => {
        void ctx.session.interrupt({ sessionID: child });
        repeat = setTimeout(interrupt, interruptRepeatMs);
      };
      const stop = () => {
        if (repeat === undefined) {
          interrupt();
        }
      };
      const timer =
        deadline === null
          ? undefined
          : setTimeout(
              () => {
                late = true;
                stop();
              },
              Math.max(0, deadline - Date.now()),
            );
      stops.add(stop);
      if (signal.aborted) {
        stop();
      }
      let result;
      try {
        await ctx.session.prompt({ sessionID: child, text });
        await ctx.session.wait({ sessionID: child });
        const [{ outcome }, messages] = await Promise.all([
          ctx.session.get({ sessionID: child }),
          assistantMessages(child),
        ]);
        result = outcomeOf(outcome, messages);
      } catch (error) {
        result = failed(error.message);
      } finally {
        stops.delete(stop);
        clearTimeout(timer);
        clearTimeout(repeat);
      }
      // A child that completed as the deadline passed keeps its hand-back.
      return late && result.state === "error"
        ? failed(`child deadline passed: ${result.error.message}`)
        : result;
    };

    // A tool 1.19.6 did not offer, as flavor.nix denies the rest: OpenCode
    // checks this one's `edit` permission, not its name, so no rule can deny
    // it alone. Its tool transform ran before this one.
    await ctx.tool.transform((tools) =>
      tools.remove("opencode_worktree_remove"),
    );

    await ctx.tool.transform((tools) =>
      tools.add({
        name: spawner,
        description: [
          "Starts every agent `state next` lists with SPAWN ... by this tool, all at once,",
          "and returns once each has ended, with each one's hand-back. Each gets the kernel's brief.",
          "At review, pass no agents: a reviewer's brief is wholly the kernel's.",
          "At a research step, list each agent you want, with its role and its topic:",
          "it gets the step's brief and your topic, as many as the step allows.",
        ].join(" "),
        input: {
          type: "object",
          properties: {
            agents: {
              type: "array",
              description:
                "The agents a research step starts, each with its role and topic; none at review.",
              items: {
                type: "object",
                properties: {
                  role: { type: "string" },
                  prompt: { type: "string" },
                },
                required: ["role", "prompt"],
              },
            },
          },
        },
        // Code Mode would fold it into the `execute` tool, which every
        // kategory agent is denied: the model could not call it.
        options: { codemode: false },
        execute: async (input, call) => ({
          content: await spawnAll(wantedOf(input), call.signal, call.sessionID),
        }),
      }),
    );

    await ctx.shell.hook("create.before", (shell) => {
      Object.assign(shell.env, userXdg);
      shell.env.STATE_SPAWNER = spawner;
    });

    // Before each of a session's model requests: its first starts it, with
    // the agent and model it runs on, which the prompt hook does not name.
    await ctx.session.hook("context", async (request) => {
      const { sessionID } = request;
      remember(sessionID, request.agent);
      models.set(sessionID, request.model);
      if (!started.has(sessionID)) {
        started.add(sessionID);
        const { time } = await info(sessionID);
        const said = await ask(sessionID, "message", {
          first: true,
          created: time.created >= loadedAt,
          model: request.model,
        });
        queue(sessionID, said.context);
      }
      // A finished child's hand-back reaches this request, whether or not
      // its session.synthetic came.
      await endFinishedUnder(sessionID, []);
      if ((await rootOf(sessionID)) === sessionID) {
        request.system.push(
          textPart(roleLeadProse.get(request.agent) ?? leadProse),
        );
      }
      request.system.push(...(queued.get(sessionID) ?? []).map(textPart));
      queued.delete(sessionID);
    });

    await ctx.tool.hook("execute.before", async (call) => {
      remember(call.sessionID, call.agent);
      const said = await ask(call.sessionID, "before", {
        tool: call.tool,
        args: call.input,
        callID: call.id,
        history: commands.get(call.sessionID) ?? [],
        model: models.get(call.sessionID) ?? null,
        agentModels: await agentModels(),
      });
      if (shellTools.has(call.tool)) {
        commands.set(
          call.sessionID,
          [...(commands.get(call.sessionID) ?? []), call.input.command].slice(
            -historyLength,
          ),
        );
      }
      if (said.deny !== undefined) {
        throw new Error(said.deny);
      }
      if (said.args !== undefined) {
        call.input = said.args;
      }
      if (said.context !== undefined) {
        held.set(call.id, said.context);
      }
    });

    await ctx.tool.hook("execute.after", async (call) => {
      const before = held.get(call.id);
      held.delete(call.id);
      // The subagent tool runs its child in the background.
      if (call.status === "completed" && call.tool === taskTool) {
        running.set(call.result.metadata.sessionID, call.sessionID);
      }
      const said = await ask(call.sessionID, "after", {
        tool: call.tool,
        args: call.input,
        callID: call.id,
        status: call.status,
        result: call.result,
        messages: await assistantMessages(call.sessionID),
      });
      switch (call.status) {
        // A failed call has no result to carry notes.
        case "error":
          return;
        case "completed": {
          const notes = [
            before,
            said.context,
            ...freshRules(call.sessionID, said.rules ?? []),
          ].filter((note) => note !== undefined);
          if (notes.length > 0) {
            call.result = {
              ...call.result,
              content: [
                ...contentOf(call.result.content),
                ...notes.map(textPart),
              ],
            };
          }
          return;
        }
      }
    });

    // Before a compaction's model request, while context() still holds the
    // messages it will drop: kept, so each later stop still sends them.
    await ctx.session.hook("compaction", async ({ sessionID }) => {
      compacted.set(sessionID, await assistantMessages(sessionID));
    });

    // Awaited, before the session goes idle: the lead's stop, with its
    // requests, lands before `run` can exit.
    await ctx.session.hook("experimental.idle", async (idle) => {
      const { sessionID } = idle;
      const children = idle.background
        .filter((job) => job.kind === "subagent" && job.sessionID === sessionID)
        .map((job) => job.childSessionID);
      await endFinishedUnder(sessionID, children);
      const said = await ask(sessionID, "idle", {
        running: children,
        messages: await assistantMessages(sessionID),
      });
      queue(sessionID, said.context);
    });
  },
};

// The adapter's answer to one envelope, or a note that it failed.
async function answer(envelope) {
  const ran = await run(adapter, adapterArgs, {
    env: { ...process.env, ...userXdg },
    input: JSON.stringify(envelope),
  });
  return ran.status === 0
    ? JSON.parse(ran.stdout)
    : {
        context: `agent-hook-opencode failed, so no hook judged this: ${ran.why}`,
      };
}

// A command run to its end with `input` on its stdin: its exit status (null
// when it could not start), its stdout, and its stderr or why it did not
// start.
function run(command, args, { input = "", ...options }) {
  return new Promise((resolve) => {
    const child = spawn(command, args, options);
    let stdout = "";
    let stderr = "";
    child.stdout.setEncoding("utf8").on("data", (chunk) => {
      stdout += chunk;
    });
    child.stderr.setEncoding("utf8").on("data", (chunk) => {
      stderr += chunk;
    });
    // A command that exits before reading its input breaks the pipe: its
    // status says what happened, not the write.
    child.stdin.on("error", () => undefined);
    child.on("error", (error) =>
      resolve({ status: null, stdout, why: error.message }),
    );
    child.on("close", (status) => resolve({ status, stdout, why: stderr }));
    child.stdin.end(input);
  });
}

// A text as a system prompt's part, or a tool result's.
function textPart(text) {
  return { type: "text", text };
}

// Older messages then newer ones, each id once: a message both hold is taken
// from the newer, where it may have finished since.
function newestOf(older, newer) {
  const ids = new Set(newer.map((message) => message.id));
  return [...older.filter((message) => !ids.has(message.id)), ...newer];
}

// A tool result's content as a list of parts: OpenCode allows a bare string.
function contentOf(content) {
  return typeof content === "string" ? [textPart(content)] : content;
}

// A child that failed, as its failed envelope tells it.
function failed(message) {
  return { state: "error", error: { type: "spawner", message } };
}

// A waited-on child's outcome as its end: a stopped one failed, as the
// kernel counts an attempt the spawner gave up on.
function outcomeOf(outcome, messages) {
  const last = messages.at(-1);
  switch (outcome) {
    case "succeeded":
      return { state: "completed", text: textOf(last), messages };
    case "failed":
      return last?.error === undefined
        ? failed("the child failed")
        : { state: "error", error: last.error };
    case "interrupted":
      return failed("the spawner stopped the child");
    default:
      return failed(`the child ended with no outcome: ${outcome}`);
  }
}

// A message's text parts, as the subagent tool hands back a child's last.
function textOf(message) {
  return (message?.content ?? [])
    .filter((part) => part.type === "text")
    .map((part) => part.text)
    .join("\n");
}

// The agents the lead asked for, parsed once: each keeps its place in the
// call, which names it.
function wantedOf(input) {
  // None given is none wanted, as at review.
  const agents = input.agents ?? [];
  if (!Array.isArray(agents)) {
    throw new Error("agents must be a list");
  }
  return agents.map((agent, index) => {
    if (typeof agent?.role !== "string" || typeof agent?.prompt !== "string") {
      throw new Error(`agents[${index}] needs a role and a prompt`);
    }
    return {
      key: `agent ${index + 1}`,
      role: agent.role,
      prompt: agent.prompt,
    };
  });
}

// The ready list (the kernel's App.Ready, version 1), parsed once:
// anything else fails the call.
function readyOf(json) {
  if (json.version !== 1) {
    throw new Error(`state next --json printed version ${json.version}, not 1`);
  }
  if (json.spawning !== "lead" && json.spawning !== "spawner") {
    throw new Error(`state next --json named no spawning: ${json.spawning}`);
  }
  return {
    spawning: json.spawning,
    deadline: json.deadline === null ? null : Date.parse(json.deadline),
    spawns: json.spawns.map(({ role, assignment, allowed, brief }) =>
      assignment === null
        ? // The step's own spawn: null allows one per group, which the
          // kernel does not count.
          { kind: "step", role, allowed: allowed ?? Infinity, brief }
        : {
            kind: "assigned",
            key: `${role} ${assignment.kind} ${assignment.id}`,
            role,
            brief,
            description: `${role} ${assignment.id}`,
          },
    ),
  };
}

// What starts now: each assignment listed that is neither running nor
// refused, and for a step's spawn the lead's agents of its role, as many as
// it allows, its brief then the agent's topic. Also the lead's agents left.
function startsOf(spawns, wanted, busy) {
  let left = wanted;
  const starts = [];
  for (const spawn of spawns) {
    switch (spawn.kind) {
      case "assigned":
        if (!busy.has(spawn.key)) {
          starts.push(spawn);
        }
        break;
      case "step": {
        const taken = left
          .filter((agent) => agent.role === spawn.role)
          .slice(0, spawn.allowed);
        left = left.filter((agent) => !taken.includes(agent));
        starts.push(
          ...taken.map((agent) => ({
            key: agent.key,
            role: agent.role,
            brief: `${spawn.brief}\n\n${agent.prompt}`,
            description: `${agent.role}, ${agent.key}`,
          })),
        );
        break;
      }
    }
  }
  return { starts, left };
}

// The roles a ready list lets the lead name: each step's spawn with room
// left. An assignment's brief is the kernel's, never the lead's to ask for.
function openRolesOf(spawns) {
  const roles = spawns.flatMap((spawn) => {
    switch (spawn.kind) {
      case "assigned":
        return [];
      case "step":
        return spawn.allowed > 0 ? [spawn.role] : [];
    }
  });
  return [...new Set(roles)];
}

// A child's end, as the subagent tool's notice tells it.
function taskOutput(child, result) {
  const text = result.state === "error" ? result.error.message : result.text;
  return [`<task id="${child}" state="${result.state}">`, text, "</task>"].join(
    "\n",
  );
}

// The tool's result: each child's end, then what never started, with the
// roles the ready list allows (open), then the hooks' notes once each, an
// adapter's failure among them.
function reportOf(ended, left, open) {
  const lines = ended.map(([start, outcome]) => {
    switch (outcome.kind) {
      case "ended":
        return taskOutput(outcome.child, outcome.result);
      case "denied":
        return `Denied: ${start.description}: ${outcome.why}`;
      case "broken":
        return `The spawner failed on ${start.description}: ${outcome.why}`;
    }
  });
  const allows = open.length > 0 ? `. It allows: ${open.join(", ")}.` : "";
  const unasked = left.map(
    (agent) =>
      `Not started: ${agent.role}, ${agent.key}: the ready list allowed no more of it${allows}`,
  );
  const notes = new Set(
    ended.flatMap(([, outcome]) =>
      (outcome.result?.notes ?? []).filter((note) => note !== undefined),
    ),
  );
  const report = [...lines, ...unasked, ...notes];
  return report.length > 0
    ? report.join("\n\n")
    : "Nothing started: the ready list held no spawn for this tool.";
}
