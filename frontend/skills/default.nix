{
  pkgs,
  lib ? pkgs.lib,
  ...
}:

let
  inherit (import ./lib.nix { inherit pkgs lib; })
    selectSource
    mergeSources
    mkSkillFarm
    mkCheck
    frontmatter
    ;

  # Third-party skill sets. Each source says where to search and exactly which
  # skills to install - nothing is taken implicitly, so an upstream repo growing
  # new skills never silently changes what lands in ~/.claude/skills.
  #
  # Names are bare: `roots` is walked recursively for SKILL.md directories, so
  # upstream can reorganise its categories without breaking this list. A missing
  # or ambiguous name aborts evaluation.
  #
  # Empty today. To add a source: .claude/rules/agents-skills.md, "Adding a
  # skill".
  sources = { };

  # Custom skills committed under ./custom. Only names listed here are installed;
  # any other directory stays committed as a draft. See ./custom/README.md.
  custom = [
    "10x-engineer" # /10x-engineer - run engineers across issues and repos, merge what the user approved, in the tenx profile
    "android" # Android and Kotlin Multiplatform builds on a host's global toolchain, read by path; for a host profile that lists it
    "architect" # /architect - design talk on abstraction levels on the state kernel: an issue, a doc or one child engineer
    "category-theory-doc" # Category Theory model of a design; a user command (/category-theory-doc) with no reader until the standards-plan lens reads it by path (#612 task p3)
    "chief" # /chief - manage every agent session from one: relay answers, launch, merge, triage; a user command that never gets a reader, in the tenx profile
    "close-gaps" # /close-gaps - sweep the recorded agent gaps: close, build the clear wins, ask about the rest; a user command in no profile until the main-sync PR after #848 T5 adds its profile line and drops the .claude/skills symlink
    "deep-security" # DEEP security checklists of a review, read by path by the review-lead and blockers-reviewer at the sensitive tier
    "domain-modeling" # fork of mattpocock's domain-modeling, read by path when a task changes the domain model
    "engineer" # /engineer - deliver a feature end to end; preloaded by the engineer agent
    "grilling" # fork of mattpocock's grilling, one text question at a time; the engineer's interview reads it by path
    "pr-description" # PR body from the repo template or a default format, model-invoked before gh pr create
    "presenting" # the one format for showing a person a change: six blocks, their rules and a check
    "qa" # /qa - plan, run and record QA proof on a PR, report-only on bugs, only when the user asks
    "ui-coding" # UI-specific rules on top of the engineering instructions, read by path on UI work
    "upgrader" # bring a repo to the agent setup standard; a user command (/upgrader) with no reader, installed by the base profile
  ];

  # Custom skills go through the same resolution as external sources so they get
  # the same collision detection and validation.
  customSource = {
    # A script's test and a skill's vision sit beside it and stay out of the
    # deployed skill: they serve those who change it.
    src = lib.fileset.toSource {
      root = ./.;
      fileset = lib.fileset.difference ./custom (
        lib.fileset.fileFilter (
          file: file.name == "VISION.md" || (lib.hasPrefix "test_" file.name && file.hasExt "py")
        ) ./custom
      );
    };
    roots = [ "custom" ];
    skills = custom;
  };

  all = mergeSources (
    lib.mapAttrsToList (name: source: {
      inherit name;
      skills = selectSource name source;
    }) sources
    ++ [
      {
        name = "custom";
        skills = selectSource "custom" customSource;
      }
    ]
  );
in
{
  # name -> store path of the skill directory.
  inherit all;

  names = lib.attrNames all;

  # mkSkillFarm <farm-name> <names> - a store directory of symlinks for one
  # Claude flavor to link into ~/.claude/skills.
  mkSkillFarm = mkSkillFarm all;

  check = mkCheck all;

  # The same validation for skills outside this catalog, such as the factory
  # admin agent's project-scoped ones.
  inherit mkCheck;

  # For checks outside this catalog that parse a markdown file's frontmatter.
  inherit frontmatter;
}
