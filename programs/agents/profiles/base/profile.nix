# What every setup gets. agent.md reaches every agent, subagent roles included;
# common.md every subagent role and no lead; lead.md is the lead's own role, and
# the lead also gets the engineering, Checks, Fuel, glossary and state-lead
# topics.
{
  mkFragment,
  mkInstructions,
  topics,
  ctx,
  state,
  vale-house,
  pr-ci-wait,
  ast-grep,
  olog,
  ...
}:
{
  # Every flavor gets these. An optional skill stays installed here because
  # the prose every flavor loads names its path (.claude/rules/agents-skills.md).
  # /10x-engineer is in the tenx profile instead, out of the review flavor.
  skills = [
    "architect"
    "category-theory-doc"
    "deep-security"
    "engineer"
    "domain-modeling"
    "grilling"
    "pr-description"
    "presenting"
    "qa"
    "ui-coding"
    "upgrader"
  ];
  instructions = mkInstructions {
    forAll = [
      (mkFragment {
        layer = "agent";
        file = ../../instructions/agent.md;
      })
    ];
    # What every subagent role needs and no lead does (roles/shared/common.md).
    forRole = [
      (mkFragment {
        layer = "agent";
        file = ../../roles/shared/common.md;
      })
    ];
    forLead = [
      (mkFragment {
        layer = "role";
        file = ../../instructions/lead.md;
      })
      topics.engineering
      topics.checks
      topics.fuel
      topics.fuelLead
      topics.glossary
      topics.stateLead
    ];
  };
  # On PATH in every session, whatever the project: `ctx`, the review diff in
  # a cached folder, `state`, the engineer flow's event log, `vale-house`, vale
  # with the house style for prose (programs/agents/vale), `pr-ci-wait`, the
  # lead's CI wait on a PR, `ast-grep`, structural code search and rewrite,
  # and `olog`, which checks and draws the category-theorist's ologs.
  # /qa's browser tooling is the `qa` profile's.
  runtime = [
    ctx
    state
    vale-house
    pr-ci-wait
    ast-grep
    olog
  ];
  # The state hooks (the kernel's hooks.nix, as `state.hooks`) keep the
  # engineer flow's record as the agents work; a worktree with no `state` run,
  # or whose run is over, hears nothing from them. The guards stop large
  # reads, foreground waits, secret reads and a context past its limit.
  hooks = [
    state.hooks
    ../../hooks/guards/hooks.nix
  ];
}
