# The step table of #351's flows (#360 "Step table schema"): plain data, one
# row per step of the kernel's `Engine.Graph.Step`. A step's types and
# outcomes are the kernel's alone: a row holds only what the kernel lacks.
# The runner is a sum, checked by flows/default.nix:
#   { runner = "inline"; task; }        the lead runs the step itself
#   { runner = "<role>"; lead; task; }  a subagent of that role runs it
# `task` is what the runner executes: `state next` prints it, after `lead`,
# the lead's part, for a subagent's step; `state brief` prints it alone, as a
# worker's start context holds it.
#
# The profile (#351 section 8) every role's record is derived from
# (lib/derive.nix): `tools` the step uses, as role capabilities (`delegate`
# comes from a `spawn:` op); `skills` its runner preloads; `prose` the
# instruction fragments it reads, by name (frontend/default.nix);
# `ops` what it may call: `ask`, `await`, `notify`, `spawn:<role>`. `flows`
# names the flows the step is in, `engineer`, `10x`, `architect`, `upgrader`, `fleet` or `review`. A role leads
# the flow named after it, the review-lead the `review` flow (the kernel's `Run.Role`, and
# flows/default.nix's `leads`), so the `engineer` flow's inline rows are the engineer role's.
# `offFlow` is a `role`'s work outside the flows: the
# kernel never sees it, and only the derivation reads it.
#
# `references`, on the reviewers step only, is the deep-security references'
# rendered lines (skills/custom/deep-security/references.nix): the kernel
# prints them in every verifier's brief.
{ securityReferences }:
let
  # The flows that gather, derisk and plan before they deliver: the planning
  # rows list them all.
  planningFlows = [
    "engineer"
    "10x"
    "architect"
    "upgrader"
  ];

  # The flows that settle a design and hand it on: adopted, as an issue, and
  # as a 10x's prompt.
  handoffFlows = [
    "architect"
    "upgrader"
  ];

  # The engineering instructions and glossary, the checks, the Fuel rules, the
  # run rules the lead reads at every step it decides to run or skip, and the
  # lead's run-log rules.
  leadProse = engProse ++ [
    "topics/glossary.md"
    "topics/checks.md"
    "topics/fuel.md"
    "topics/fuel-lead.md"
    "topics/state-lead.md"
  ];

  # The engineering instructions, as four nested sets: each is the smaller one
  # plus one fragment, and engProse is all of them. A role that neither writes
  # nor reviews code gets the smallest set its job needs, and one in doubt gets
  # engProse. The glossary goes only to a lead (leadProse, reviewLeadProse): a
  # worker's own prose defines the terms it uses. The Fuel rules go only to a
  # role with Fuel rows (`fuelSkills` in frontend/default.nix).
  thinkingProse = [ "topics/engineering.md" ];
  # path-rules.md has no heading: it is one more bullet of Reading code, the
  # last section of engineering.md, so it comes right after that file.
  # contexts.lock names its text `(start)`.
  readingProse = thinkingProse ++ [ "topics/path-rules.md" ];
  structureProse = readingProse ++ [ "topics/structure.md" ];
  engProse = structureProse ++ [ "topics/coding.md" ];

  # A role that reads and reports, changing nothing: the large-fixes
  # re-review's `reviewer`, a review-lead's lanes and requirement groups, the
  # skill dry run, the QA evidence check and the 10x audit.
  inspect = {
    role = "reviewer";
    tools = [
      "read"
      "shell"
    ];
    skills = [ ];
    prose = engProse;
    ops = [ ];
  };

  # The roles a review-lead's reviewers run as, `<lane>-reviewer` for a
  # locked lane and `requirement-reviewer` for a requirement group (`roleOf`
  # in Facts/Review/Logic/Evolve.hs). The review-lead spawns the one each SPAWN
  # line names. Read from the `roles/*-reviewer` folders, so each is named
  # once.
  reviewerRoles = builtins.filter (name: builtins.match ".+-reviewer" name != null) (
    builtins.attrNames (builtins.readDir ../roles)
  );

  # A review role's prose: the bar every review role judges at, the shared
  # review texts it reads, and the engineering instructions.
  reviewProse = texts: [ "shared/bar.md" ] ++ texts ++ engProse;

  # A reviewer's shared text is the one its lane holds with the review-lead
  # or a requirement group. The blockers reviewer alone reads the
  # deep-security references' list.
  reviewerProse =
    role:
    reviewProse (
      {
        blockers-reviewer = [
          "shared/blockers.md"
          "blockers-reviewer/deep-security.md"
        ];
        data-model-reviewer = [ "shared/data-model.md" ];
        regressions-reviewer = [ "shared/regressions.md" ];
        requirement-reviewer = [ "shared/regressions.md" ];
      }
      .${role} or [ ]
    );

  # The review-lead's own sweeps and judging read Blockers and Data model. A
  # lead, it reads the glossary, runs checks and has Fuel rows.
  reviewLeadProse =
    reviewProse [
      "shared/blockers.md"
      "shared/data-model.md"
    ]
    ++ [
      "topics/glossary.md"
      "topics/checks.md"
      "topics/fuel.md"
    ];

  # A research role's prose: researching.md, the rules every role that finds
  # facts follows, on top of `rules`, the engineering set its job needs.
  researchProse = rules: [ "shared/researching.md" ] ++ rules;

  # The research roles whose context limits end in a report, not a commit
  # (REPORT_TEXTS in hooks/guards/context-guard/context-guard.py).
  reportingProse = rules: researchProse rules ++ [ "shared/report-limit.md" ];

  # The researcher's own rows add its Fuel rules: of the research roles, only
  # it has Fuel rows.
  researcherProse = reportingProse thinkingProse ++ [ "topics/fuel.md" ];

  # How a research loop's lead spends its Fuel row `row` on fact groups.
  factGroups =
    row:
    "merging groups to fit your ${row} Fuel row and spawning none when no decision depends on the answer. An open question in a hand-back is one more fact group, for a fresh researcher: its `known` names the old notes file, its topic has a new name. With no room left in the row, carry it as unknown";

  # What a research step's prompt holds, `notes` the earlier notes it names.
  researchPrompt =
    notes:
    "Your prompt holds `Fuel: <level>`; the topic; `notes`, a unique directory under `/tmp`; `roots`, absolute worktree or clone paths and URLs, code as `<path> at origin/main <sha>` with the area's rule files; `questions`, each with the decision it feeds; and `known`, the facts already settled and ${notes}.";

  # A research loop's interview, gather's or derisk's: `what` opens it, and
  # `loop` and `step` name its events, as `Flows.Blocks.Logic.Block.researchLoop` makes them.
  researchInterview =
    {
      loop,
      step,
      what,
    }:
    "${what} as the `grilling` skill says - read its SKILL.md first; one question at a time, each through `state ask`; once this round's are answered, `state record ${step}.asked` takes you back to the ${loop}. There `state record ${loop}.research` spawns a researcher for any fact an answer opens, and `state record ${loop}.enough`, when nothing is open, waits for every researcher a hook recorded: pipe the hand-back of one you recorded by hand into `state handback researcher` first. At either Fuel budget's end, asked whether to go on: yes is `state record extend <why>`, no is `state record ${loop}.enough`.";

  # The kernel picks the spawn mode per interface (`Advice.inBackground`): a
  # subagent's run spawns in the foreground. A lead's text defers to it.
  spawnMode = "in the background or not as its SPAWN line says";

  # A code-writing role's prose: building.md points at the engineering
  # instructions, so the two travel together, and its checks.
  buildingProse = [ "shared/building.md" ] ++ engProse ++ [ "topics/checks.md" ];

  # What every refine pass holds to, and where it writes its findings: the
  # pass name gives the file, so the lead finds each pass's table.
  refineRules =
    pass:
    "You report findings and never edit the plan: the lead decides each row. Keep the plan's goals and intent: a change still meets every goal and every decision the user made, and the settled Decisions of a design issue or a parent's brief stand as written. Write the table to `<notes>/refine-${pass}.md`, `<notes>` the directory your prompt names.";

  # The findings every refine pass hands back, one table the lead applies to
  # the plan. GFM splits a row on a bare pipe, hence the escape.
  findingFormat = "Hand back one table, `| Concern | Finding | Change | Source | Confidence |`: Source a `path:line`, or a standard's id, section and URL; Confidence high when read in the source, medium from a partial or secondary source, low when inferred. Escape a pipe inside a cell as `\\|`. No row: say \"nothing to change, because ...\".";

  # The 10x's steps around its engineers' fan-out.
  fanSteps = {
    breakdown = {
      runner = "inline";
      task = "Break the confirmed plan into tasks: add each with `state task add`.";
      tools = [
        "read"
        "edit"
        "shell"
      ];
      skills = [ "10x-engineer" ];
      prose = leadProse;
      ops = [ ];
      flows = [ "10x" ];
    };
    merge = {
      runner = "inline";
      task = "Merge: the review queue, the merge loop and the final audit, or a next round, as the 10x skill's Merge says. An epic child merges once reviewed, with no approval wait; a PR to main waits for the user's approval. An epic's PR red or conflicting: the skill's Red epic. Never ask the user what the fix should be.";
      tools = [ "shell" ];
      skills = [ "10x-engineer" ];
      prose = [ ];
      ops = [
        "await"
        "notify"
      ];
      flows = [ "10x" ];
    };
  };

  # The architect's talk actions, each back to its discussion's pick: run by
  # the lead, but for the review-lead it spawns. The skill holds the prose.
  architectSteps =
    let
      architectStep =
        step:
        {
          runner = "inline";
          skills = [ "architect" ];
          prose = leadProse;
          ops = [ ];
          flows = [ "architect" ];
        }
        // step;
    in
    {
      discuss = architectStep {
        task = "Discuss: this round's design questions one at a time, each through `state ask` and answered before the next, never two at once. First send the Explain message: the context, and pseudo-code or a diagram; then the question as text, your recommendation first, in the same turn, for each question. Once the round's last question is answered, run `state record discuss.asked`, back to the discussion's pick. There `research` spawns a researcher for any fact an answer opens, and `enough`, when nothing is open, waits for every researcher a hook recorded: pipe the hand-back of one you recorded by hand into `state handback researcher` first. At any Fuel budget's end, asked whether to go on: yes is `extend <why>`, no is `enough`.";
        tools = [
          "read"
          "web"
        ];
        ops = [ "ask" ];
      };
      explain = architectStep {
        task = "Explain: answer at the level the question needs, as the skill says, and note each finding with `state note --topic <topic> --label <level> --tier core|useful|archive '<finding>'`. Then run `state record explain.done`.";
        tools = [
          "read"
          "shell"
          "web"
        ];
      };
      ticket = architectStep {
        task = "Issue: write the design so far into the issue the request named, or a new one, as the skill says. Then run `state record ticket.written <url>`.";
        tools = [ "shell" ];
        flows = handoffFlows;
      };
      doc = architectStep {
        task = "Doc: write or edit a markdown file where the user asks, in the repo or the notes directory, as the skill says. Commit only when the user asks. Then run `state record doc.written <path>`.";
        tools = [
          "read"
          "edit"
          "shell"
        ];
      };
      brief = architectStep {
        task = "Brief: write the prompt for an engineer or a 10x to `<notes>/prompt-<topic>.md`, `<topic>` a short name for what it builds, as the skill's Prompt says. Then run its `written` option with the file's path: the prompt is printed for the user, or handed to the child engineer spawned on it.";
        tools = [
          "read"
          "edit"
        ];
        flows = handoffFlows;
      };
      review_code = {
        runner = "review-lead";
        lead = "Review: spawn a review-lead on the code the talk names, ${spawnMode}; the hooks record its spawn and hand-back. Relay its findings into the talk as it hands back. Its task:";
        task = "Review the code, branch or PR your prompt names without a run, as your role's Steps say, and hand back the report your role's Output names.";
        tools = [
          "read"
          "shell"
        ];
        skills = [ ];
        prose = reviewLeadProse;
        ops = [ "spawn:reviewer" ];
        flows = [ "architect" ];
      };
    };

  # The review flow's steps, each run by the review-lead that leads it, with
  # the prose of its steps in the engineer's flow: a split role's prose is
  # the same on every step.
  reviewSteps =
    let
      reviewStep =
        step:
        {
          runner = "inline";
          tools = [
            "read"
            "shell"
          ];
          skills = [ ];
          prose = reviewLeadProse;
          ops = [ ];
          flows = [
            "review"
            "pr-review"
          ];
        }
        // step;
    in
    {
      # Taken by `state next` itself, which logs every source the shell reads.
      gather = reviewStep {
        task = "Review: `state next` reads the PR, the diff and the repo's rules, logs each as a source and records `gather.done` itself. Once it has passed gather, before the first researcher, write the diff, the intent and the mutation data as your role's gather says.";
      };
      review_plan = reviewStep {
        task = "Review: plan the review as your role's review_plan says. Add each requirement with `state requirement add --source <plan|pr_body|linked_issue> '<text>'`, single-quoted with no apostrophe inside, by where it comes from, `plan` for one in your prompt (under `--parent`, none: the parent's are the run's). Then run `state requirements > <requirements>`: the requirement reviewers read that file. For a large diff, split it into shards by context with `state shard add`, as `state next` shows it (`state shard drop <id>` to redo one): every file in some shard, every assigned path covering a file (Partition), at most your Files per shard each, and two or more shards hold shard `seams`. Name with `--port` each path whose code a shard moves or rewrites. Leave out files no reviewer needs with `state shard defer <path> --why \"<why>\"`: they still count as unread. Bug lanes review each shard but a `--tests` one, house-rules and tests two adjacent ones, requirement groups `seams` alone, within your Reviewers per plan cap. Run `state record review_plan.done <docs-only|code|sensitive> <R<number>,...>` with the facts that hold (`--changes-model`, `--changes-tests`, `--sweep-hit`), one `R<number>,...` argument per group and none for no group. The kernel seeds the locked reviewers from the tier and facts, house-rules always: never drop one.";
      };
      # Only the pr-review's skeptic names causes for the lead to own.
      owners = reviewStep {
        flows = [ "pr-review" ];
        task = "Review: the skeptic's causes are in now. Give each one a planted lane's reviewer as its owner with `state cause <id> --owner <lane>`, or settle it with `state cause <id> --settled --why \"<why>\"` when no lane answers for it. Then run `state record owners.done`.";
      };
      # Forked: each reviewer runs it while the run awaits the group of reviewers.
      review_group = reviewStep {
        runner = "reviewer";
        prose = reviewerProse "reviewer";
        lead = "Review: spawn the role each SPAWN line names, as its line says, all in one message, its prompt as your role's review_group says. The await moves on by itself once each handed back. Each reviewer's task:";
        task = "Review the diff for the lane or requirement group your prompt names, as your role and prompt say, and hand back as the bar's Return says: `READY`, then the Coverage, Findings and Requirements block.";
        references = securityReferences;
      };
      triage = reviewStep {
        task = "Review: triage the reviewers' findings and settle each requirement as your role's triage says. Then run `state record triage.done` with: one `--decide` for each finding the run logged, by the id `state next` lists, a reviewer's or an earlier review's on the PR; and one `--verdict` for each live requirement. The kept findings are the rows. `state next` lists every form a decision takes. A dispute's why goes in `dropped:disputed:<why>`; `--note <finding-id>=<why>` adds an optional note to any discard. Only an earlier round's finding is dropped as fixed or refuted. Settle each reviewer's concern `state next` lists first: `state concern raise` its findings, or drop it with `--decide <concern-id>=dropped:<reason>`. A refusal names each logged finding and concern still undecided.";
      };
      # Taken by the kernel in triage.done's write, which plants the verifier groups.
      verify_plan = reviewStep {
        flows = [ "pr-review" ];
        task = "Review: the kernel planted a verifier group for the kept findings as triage was done; nothing to record.";
      };
      # Forked: each verifier runs it while the run awaits the group of verifiers.
      verify = reviewStep {
        runner = "verifier";
        prose = reviewProse [ ];
        flows = [ "pr-review" ];
        lead = "Review: spawn a verifier for each SPAWN line, as its line says, all in one message, its prompt the whole output of `state brief verifier --verifier <group>`, pasted as printed: the spawn hook refuses any other prompt. The await moves on by itself once each group is settled. Each verifier's task:";
        task = "Check each finding your prompt lists against the PR's code, as your role says, and hand back a verdict for each.";
      };
      verified = reviewStep {
        flows = [ "pr-review" ];
        tools = [ ];
        task = "Review: every verifier group is settled; nothing to record.";
      };
      handback = reviewStep {
        task = "Review: run `state record handback.done --assessment '<text>'`, single-quoted with no apostrophe inside, with the one line your role's handback says: the kernel renders the report and derives the verdict from your triage. Then run `state next` once more and hand back as it says, naming your run under `--parent`.";
      };
    };

  # In `gaps` too: a round has no `ready`. AdviceLint takes `<details>` for a slot.
  placeDecisions = "put what `state report decisions --run <run> --pr` prints into the PR body: in place of the block whose markers name this run, else after the last details block, but above QA's";
in
{
  steps = {
    research = {
      runner = "researcher";
      lead = "Gather: spawn a researcher per open fact group, ${spawnMode}, ${factGroups "Researchers"}; the hooks record each spawn and hand-back. Each researcher's task:";
      task = "Research the open fact group your prompt names, as your role says. ${researchPrompt "earlier notes paths"}";
      tools = [
        "read"
        "shell"
        "web"
      ];
      skills = [ ];
      prose = researcherProse;
      ops = [ ];
      flows = planningFlows ++ [
        "review"
        "fleet"
      ];
    };
    interview = {
      runner = "inline";
      task = researchInterview {
        loop = "gather";
        step = "interview";
        what = "Gather: interview";
      };
      # The task reads grilling's SKILL.md (agent.md says where skills live),
      # so grilling must stay installed in every profile the engineer runs in.
      tools = [ "read" ];
      skills = [ "engineer" ];
      prose = leadProse;
      ops = [ "ask" ];
      flows = [
        "engineer"
        "10x"
        "upgrader"
      ];
    };
    derisk_research = {
      runner = "researcher";
      lead = "Derisk: spawn one skeptic first, ${spawnMode}, naming the notes so far; then a researcher per fact group it opens, ${factGroups "Derisk researchers"}; the hooks record each spawn and hand-back. Each one's task:";
      task = "Derisk the work before it is decided, as your role says: a skeptic runs a pre-mortem on the notes, a researcher answers the fact group your prompt names. ${researchPrompt "the notes paths so far"}";
      tools = [
        "read"
        "shell"
        "web"
      ];
      skills = [ ];
      prose = researcherProse;
      ops = [ ];
      flows = planningFlows ++ [
        "review"
        "pr-review"
      ];
    };
    derisk_interview = {
      runner = "inline";
      task = researchInterview {
        loop = "derisk";
        step = "derisk_interview";
        what = "Derisk: ask the user what earlier questions skipped - the product, the approach, missing information - and turn each unknown that costs a lot to find out into a question; note each fact no one can settle now as a known unknown for the plan. Interview";
      };
      tools = [ "read" ];
      skills = [ "engineer" ];
      prose = leadProse;
      ops = [ "ask" ];
      flows = planningFlows;
    };
    notes = {
      runner = "inline";
      task = "Notes: merge every researcher's hand-back into your notes, each fact once, then run its `done` option.";
      tools = [ "read" ];
      skills = [ ];
      prose = leadProse;
      ops = [ ];
      # The review flow runs this step too, but leaves it out here: the kernel
      # finds a row by step name alone, and `flows` only feeds lib/derive.nix.
      # Listed, its leadProse would differ from the review rows' prose, and
      # derive refuses a split role whose steps' prose differs. The
      # review-lead already holds the `read` this row needs.
      flows = planningFlows ++ [ "fleet" ];
    };
    # The upgrader's first step: the lead runs the detector itself, so its
    # report is in the notes before the mode pick.
    detect = {
      runner = "inline";
      task = "Detect: run `upgrader-detect` in the target repo and write its stdout to `<notes>/detect.json`. Summarize its verdict and each missing item into `<notes>/notes.md`: a run that stops at the mode pick ends with that report. Then run its `done` option. On a non-zero exit, show the user its stderr line and record nothing. At the mode pick, recommend `bootstrap` when its `verdict.kind` is `below`, and `stop` when it is `at_standard`.";
      tools = [
        "read"
        "edit"
        "shell"
      ];
      skills = [ ];
      prose = leadProse;
      ops = [ ];
      flows = [ "upgrader" ];
    };
    plan = {
      runner = "inline";
      task = "Propose: write the plan in the notes directory, as the skill's Propose block says. After a plan change it says, for each slice or task built or at work: keep, rework or drop.";
      tools = [
        "read"
        "edit"
      ];
      skills = [ "engineer" ];
      prose = leadProse;
      ops = [ ];
      flows = planningFlows;
    };
    simplify_plan = {
      runner = "simplify-plan";
      lead = "Propose: one agent as the SPAWN line says, naming the plan, the research notes paths and the notes directory. An adjust that changed the approach reruns every refine pass; any other adjust reruns none: record each pass's `.done` on the earlier findings.";
      task = "Review the plan your prompt names for where it could be simpler, as your role says. ${refineRules "simplify"} ${findingFormat}";
      tools = [
        "read"
        "shell"
        "web"
      ];
      skills = [ ];
      prose = researchProse structureProse;
      ops = [ ];
      flows = planningFlows;
    };
    generalize_plan = {
      runner = "generalizer";
      lead = "Propose: one agent as the SPAWN line says, naming the plan, the research notes paths and the notes directory.";
      task = "Review the plan your prompt names for special cases one clean concept could cover, as your role says. ${refineRules "generalize"} ${findingFormat}";
      tools = [
        "read"
        "shell"
        "web"
      ];
      skills = [ ];
      prose = researchProse structureProse;
      ops = [ ];
      flows = planningFlows;
    };
    standards_plan = {
      runner = "standards-plan";
      lead = "Propose: one agent as the SPAWN line says, naming the plan, the research notes paths and the notes directory.";
      task = "Review the plan your prompt names against the standards that apply to it, as your role says. ${refineRules "standards"} ${findingFormat}";
      tools = [
        "read"
        "shell"
        "web"
      ];
      skills = [ ];
      prose = researchProse readingProse;
      ops = [ ];
      flows = planningFlows;
    };
    align_plan = {
      runner = "align-plan";
      lead = "Propose: one agent as the SPAWN line says, naming the plan and the notes directory.";
      task = "Check the plan your prompt names against the engineering instructions in your context, as your role says. ${refineRules "align"} ${findingFormat}";
      tools = [
        "read"
        "shell"
      ];
      skills = [ ];
      prose = engProse;
      ops = [ ];
      flows = planningFlows;
    };
    present = {
      runner = "inline";
      task = "Propose: compose the full plan message as `engineer/references/present.md` says, in `<notes>/present.md`. Back from the user's questions at `confirm`, write `<notes>/answers.md` instead: each question answered in a line or two, then only the plan lines that changed, or \"no change\". Never re-send the whole plan. Ask nothing: `confirm` asks.";
      tools = [ "read" ];
      skills = [ "engineer" ];
      prose = leadProse;
      ops = [ ];
      flows = planningFlows;
    };
    confirm = {
      runner = "inline";
      task = "Propose: one message, `<notes>/present.md` (back from questions: `<notes>/answers.md`), then one Confirm question as its final text with exactly three options: \"Yes, build it (Recommended)\" (10x: \"Yes, start (Recommended)\"; architect: \"Yes, adopt it (Recommended)\"; upgrader: \"Yes, file it (Recommended)\"), \"No, adjust\", \"Ask questions first\". Record the answer: yes `state record confirm.confirmed`; a change `state replan '<words>'` in the user's words, which sends the run back to plan for it (in a flow that filed an issue, the next round edits the registered issue, never files a second one); questions `state record confirm.questions`, with the user's questions kept for `present`; if they did not say, ask them first. At the Questions cap, \"Ask questions first\" is the user's yes to go on: run `state record extend <why>` first, then `state record confirm.questions`. Confirm already answered (after extend): record its answer, ask nothing.";
      tools = [ ];
      skills = [ "engineer" ];
      prose = leadProse;
      ops = [ "ask" ];
      flows = planningFlows;
    };
    adjust = {
      runner = "inline";
      task = "Propose: record what the user wants changed, in their words. The quoted heredoc keeps the shell from expanding them:\n```\nstate record adjust.done \"$(cat <<'EOF'\n<the user's correction, in one line>\nEOF\n)\"\n```\nIf they did not say, ask them first. The next research round and plan are for that correction only.";
      tools = [ ];
      skills = [ "engineer" ];
      prose = leadProse;
      ops = [ "ask" ];
      flows = planningFlows;
    };
    adopt = {
      runner = "inline";
      task = "Finalize: the design is confirmed and becomes the talk's design. Run its `done` option; `deliver` comes next, as the skill's Finalize says.";
      tools = [ ];
      skills = [ ];
      prose = leadProse;
      ops = [ ];
      flows = handoffFlows;
    };
    draft = {
      runner = "inline";
      task = "Build: branch from origin/<base>, or keep the worktree's task branch; an empty commit `Draft: <task> (plan only)`, push, and the draft PR against <base> (`gh pr create --draft --base <base>`). Its body, in the pr-description shape: the plan's six blocks, its full acceptance criteria, the `Fuel:` line, and the `Security-sensitive:` line when set.";
      tools = [ "shell" ];
      skills = [ "engineer" ];
      prose = leadProse;
      ops = [ ];
      flows = [ "engineer" ];
    };
    slice = {
      runner = "inline";
      task = "Build: add the plan's `## Slices` as they stand, one `state slice add <id> [--after <id>,..] \"<brief>\"` each.";
      tools = [ "shell" ];
      skills = [ "engineer" ];
      prose = leadProse;
      ops = [ ];
      flows = [ "engineer" ];
    };
    # Forked: each slice's implementer runs it while the run awaits the group of implementers.
    implement_slice = {
      runner = "implementer";
      lead = "Build: one implementer per ready slice, each on its own branch and worktree off the PR branch. Record each worktree's absolute path before its spawn: `state slice worktree <id> <path>`. Its prompt names the slice on a `Slice: <id>` line, runs `state brief implementer --slice <id>` and pastes its output, which then holds its `Worktree:` line. Merge each done slice into the PR branch and push it, then `state slice merged <id> <sha>`. Each implementer's task:";
      task = "Build the slice your prompt names, as the plan says.";
      tools = [
        "read"
        "edit"
        "shell"
      ];
      skills = [ ];
      prose = buildingProse;
      ops = [ ];
      flows = [ "engineer" ];
    };
    # A pure join: the run passes it at once, once every live slice is settled.
    implement = {
      runner = "inline";
      task = "Build: the slices' diffs are merged into the PR branch; nothing to record.";
      tools = [ ];
      skills = [ "engineer" ];
      prose = leadProse;
      ops = [ ];
      flows = [ "engineer" ];
    };
    refactor = {
      runner = "refactorer";
      lead = "Build: one refactorer.";
      task = "Refactor the branch's diff; hand back each bigger proposal as a Scope question.";
      tools = [
        "read"
        "edit"
        "shell"
      ];
      skills = [ ];
      prose = buildingProse ++ [ "topics/fuel.md" ];
      ops = [ ];
      flows = [ "engineer" ];
    };
    judged = {
      runner = "inline";
      task = "Review: the child review run's findings are joined; nothing to record.";
      tools = [ ];
      skills = [ "engineer" ];
      prose = leadProse;
      ops = [ ];
      flows = [ "engineer" ];
    };
    pick = {
      runner = "inline";
      task = "Review: `final` goes on to describe, where the pr-describer gets the picked rows; `loop` sends them to fixers, then a re-review, and spends one Re-review. Before `loop`, add its fix slices, `state slice add <id> [--row <label>]... [--unmet R<number>]... \"<brief>\"`, as `references/review.md`'s Fix slices says. Right after the child review, record either with no `--row` or `--verdict`, or a `--row` subset: the pick is the child's judgement, its rows and verdicts, and a clean one, no rows and no Not met (or no Re-review left), is `final`. After a re-review, pick the rows to fix and judge each requirement, as `references/review.md` says. An Unverified requirement is a verdict (`--verdict R<number>=unverified`), never a row: with no surviving Blocker or Major and no Not met, `final` with no `--row`.";
      tools = [ "read" ];
      skills = [ "engineer" ];
      prose = leadProse;
      ops = [ "ask" ];
      flows = [ "engineer" ];
    };
    # Forked: each fix slice's fixer runs it while the run awaits the group of fixers.
    fix_slice = {
      runner = "fixer";
      lead = "Review: one fixer per ready fix slice, each on its own branch and worktree off the PR branch. Record each worktree's absolute path before its spawn: `state slice worktree <id> <path>`. Its prompt names the slice on a `Slice: <id>` line, runs `state brief fixer --slice <id>` and pastes its output, never an id line alone. Merge each done slice into the PR branch and push it, then `state slice merged <id> <sha>`, the PR branch head's full sha after the merge. Each fixer's task:";
      task = "Fix the picked rows your prompt names.";
      tools = [
        "read"
        "edit"
        "shell"
      ];
      skills = [ ];
      prose = buildingProse;
      ops = [ ];
      flows = [ "engineer" ];
    };
    fix = {
      runner = "inline";
      task = "Review: every fix slice is merged into the PR branch and pushed; record its head, the full sha, with `state record fix.done <sha>`.";
      tools = [ "shell" ];
      skills = [ "engineer" ];
      prose = leadProse;
      ops = [ ];
      flows = [ "engineer" ];
    };
    re_review = {
      runner = "review-lead";
      lead = "Review: one review-lead for the fix.";
      task = "Re-review with `--fixes <sha>`, the last review's head, on the fix against the requirements file.";
      # It spawns the `reviewer`s, and continues one that skipped its files
      # where the harness has a continueAgent tool.
      tools = [
        "read"
        "shell"
        "continueAgent"
      ];
      skills = [ ];
      prose = reviewLeadProse;
      ops = [ "spawn:reviewer" ];
      flows = [ "engineer" ];
    };
    describe = {
      runner = "pr-describer";
      lead = "Describe: one pr-describer for R0 and the final round's picked rows.";
      task = "Write row R0 and fix the picked rows your prompt names.";
      tools = [
        "read"
        "edit"
        "shell"
      ];
      skills = [
        "presenting"
        "pr-description"
      ];
      prose = buildingProse;
      ops = [ ];
      flows = [ "engineer" ];
    };
    visual = {
      runner = "pr-visualizer";
      lead = "Describe: one pr-visualizer on row V0.";
      task = "Fill a missing visual in the body of the PR your prompt names, row V0.";
      tools = [
        "read"
        "edit"
        "shell"
      ];
      skills = [
        "presenting"
        "pr-description"
      ];
      prose = buildingProse;
      ops = [ ];
      flows = [ "engineer" ];
    };
    simplify_pr = {
      runner = "pr-simplifier";
      lead = "Describe: one pr-simplifier on row S0.";
      # The hand-back's shape, which pr-simplifier's role.md Output repeats, as lead
      # briefs drop this line; the kernel's refusal of a hand-back without the
      # trailer shows the same shape (App.Shell), and a kernel test fails
      # when the two differ.
      task = "Simplify the body of the PR your prompt names, row S0. Hand back `READY` on line 1, then a blank line, then `Simplified: <head sha>` as the last line.";
      tools = [
        "read"
        "edit"
        "shell"
      ];
      skills = [
        "presenting"
        "pr-description"
      ];
      prose = buildingProse;
      ops = [ ];
      flows = [ "engineer" ];
    };
    await_ci = {
      runner = "inline";
      task = "Ship: CI on the PR. `green` when every check passes; `red` names the failing checks.";
      tools = [ "shell" ];
      skills = [ "engineer" ];
      prose = leadProse;
      ops = [ "await" ];
      flows = [ "engineer" ];
    };
    fix_pr = {
      runner = "ci-fixer";
      lead = "Ship: one ci-fixer on the failing checks, as `references/review.md`'s CI fix says.";
      task = "Fix the failing checks your prompt names.";
      tools = [
        "read"
        "edit"
        "shell"
      ];
      skills = [ ];
      prose = buildingProse;
      ops = [ ];
      flows = [ "engineer" ];
    };
    ready = {
      runner = "inline";
      task = "Ship: the skill's gates. Then ${placeDecisions}. Then mark the PR ready.";
      tools = [ "shell" ];
      skills = [ "engineer" ];
      prose = leadProse;
      ops = [
        "notify"
        "spawn:checker"
      ];
      flows = [ "engineer" ];
    };
    # The run's last step: every gap logged, each naming who owns its fix.
    # A 10x lead runs it after its last round, so it covers every child.
    gaps = {
      runner = "inline";
      task = "Gaps: read this run's gaps, its child runs' included: `state report gaps --run <run>`. Log each gap the run hit but never logged: `state record gap --source <harness|code|setup> ...`. Fix each wrong source: `state gap source <run:seq> <harness|code|setup>`. A 10x lead also logs a gap only its children together show, such as one friction three children hit. For a clear duplicate of a gap a `similar:` line names, run that line's `fix: state gap same` line. Mark `fixed` each gap your brief names that a PR of this run fixes: `state gap fixed <run:seq> --pr <url>`. Fix, close or wont-fix no other gap: `close-gaps` does that. An engineer first does this: ${placeDecisions}. Then run its `done` option.";
      tools = [ "shell" ];
      skills = [ ];
      prose = leadProse;
      ops = [ ];
      flows = [
        "engineer"
        "10x"
      ];
    };
    # Every role's root: Fuel is an input, recorded as given. The lead runs it.
    fuel = {
      runner = "inline";
      tools = [ "shell" ];
      skills = [ ];
      prose = leadProse;
      ops = [ ];
      flows = planningFlows ++ [ "fleet" ];
      task = "Fuel: record the Fuel given: your brief's, parent's or request's `Fuel:` line, or the level the request asks for.";
    };
  }
  // fanSteps
  // architectSteps
  // reviewSteps;

  # Role work outside the flows: only lib/derive.nix reads it. Each role here
  # reads and reports as `inspect` does: a review-lead's reviewers, and the
  # skill dry run, the 10x audit and the QA evidence check, each its own
  # family so the hooks leave its spawn and hand-back alone.
  offFlow =
    let
      # An `inspect` row run by `role`, reading `prose`.
      inspectBy = prose: role: {
        name = role;
        value = inspect // {
          inherit role prose;
        };
      };
    in
    builtins.listToAttrs (
      map (role: inspectBy (reviewerProse role) role) reviewerRoles
      ++ map (inspectBy readingProse) [
        "skill-dry-run"
        "tenx-audit"
        "qa-evidence"
      ]
    )
    // {
      # The architect's olog, spawned from `explain`: its own family, so the
      # hooks leave its spawn and hand-back alone. `edit` writes the olog, and
      # an `edit` role carries the Checks block (`holdsCheck`).
      category_theorist = {
        role = "category-theorist";
        tools = [
          "read"
          "edit"
          "shell"
          "web"
        ];
        skills = [ ];
        prose = [ "category-theorist/example.md" ] ++ engProse ++ [ "topics/checks.md" ];
        ops = [ ];
      };
      # The full check, inside `ready` and wherever lead.md's Checks send it.
      full_check = {
        role = "checker";
        tools = [
          "read"
          "shell"
        ];
        skills = [ ];
        prose = [ "topics/checks.md" ];
        ops = [ ];
      };
      inherit inspect;
      # The /qa skill's executor.
      qa_run = {
        role = "qa-runner";
        tools = [
          "read"
          "edit"
          "shell"
          "web"
        ];
        skills = [ ];
        prose = engProse ++ [ "topics/checks.md" ];
        ops = [ ];
      };
      # The /qa skill's planner.
      qa_plan = {
        role = "qa-planner";
        tools = [
          "read"
          "shell"
          "web"
        ];
        skills = [ ];
        prose = researchProse readingProse;
        ops = [ ];
      };
      # Derisk's pre-mortem, which `derisk_research`'s lead text spawns: in
      # the researcher family, so the hooks track it as that step's researcher.
      skeptic = {
        role = "skeptic";
        tools = [
          "read"
          "shell"
          "web"
        ];
        skills = [ ];
        prose = reportingProse readingProse;
        ops = [ ];
      };
      # Chief's blind check on an answer it gives alone. `read` only: with no
      # shell it cannot run `state answer` itself.
      second_opinion = {
        role = "second-opinion";
        tools = [ "read" ];
        skills = [ ];
        prose = [ ];
        ops = [ ];
      };
      # The 10x skill's spike: one technical question, settled in a throwaway
      # clone or worktree.
      spike = {
        role = "spike";
        tools = [
          "read"
          "edit"
          "shell"
          "web"
        ];
        skills = [ ];
        prose = researchProse engProse ++ [ "topics/checks.md" ];
        ops = [ ];
      };
    };
}
