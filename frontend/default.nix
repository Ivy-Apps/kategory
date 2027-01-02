{
  pkgs,
  lib ? pkgs.lib,
  externalSrcs ? { },
  # The /qa skill's runtime package, put on PATH by the base profile.
  qa,
  # tools/haskell, whose mkPackage gives the kernel its dev tooling. An
  # argument: its scripts' shell-check is not the agent frontend's to reach.
  haskell,
  # tools/shell-check, which builds the agents' own scripts. An argument for
  # the same reason as `haskell`.
  shellCheck,
  # apps/olog, on every session's PATH. An argument: another program.
  olog,
  # name -> decrypted-file path, for the secrets THIS host provides. Paths only,
  # never values. A server or secret file whose secret is absent is dropped.
  secrets ? { },
  # Profile lists by slot, `local` or `factory`, each slot the fold of its list
  # for every reader: a host builds the flavors from its own profiles. An
  # absent key is the empty profile; another key throws.
  profiles ? { },
  ...
}:

let
  # The caller's lists, before the `profiles` binding below shadows the name.
  givenProfiles = profiles;
in
let
  instructionsLib = import ./lib/instructions.nix { inherit pkgs lib; };
  inherit (instructionsLib) mkFragment mkInstructions;
  mcpLib = import ./lib/mcp.nix { inherit pkgs lib; };
  mcpCatalog = import ./mcp { inherit (mcpLib) mkLocal mkRemote; };
  profileLib = import ./lib/profile.nix {
    inherit pkgs lib;
    instructions = instructionsLib;
    skillNames = skills.names;
    selectServers = mcpLib.selectServers mcpCatalog;
    serverNames = lib.attrNames mcpCatalog;
  };
  targets = import ./lib/targets.nix { inherit pkgs lib; };
  hooks = import ./hooks {
    inherit pkgs lib;
    packages = { inherit state guards; };
  };
  # The guards, hook programs the base profile lists (hooks/guards).
  guards = import ./hooks/guards {
    inherit pkgs;
    agentHook = hooks.module;
    editRoles = withCapability "edit";
  };
  dedupLib = import ./lib/passes/dedup.nix {
    inherit pkgs lib;
    instructions = instructionsLib;
  };
  modesLib = import ./lib/passes/modes.nix {
    inherit pkgs lib;
    roots = [
      ./skills/custom
      ./roles
      ./instructions
    ];
    rendered = lib.attrValues fuelSkills;
  };
  # Each Fuel role's SKILL.md or role.md, by its `state render fuel --role`
  # name: the file pastes that role's rows when the kernel renders a table,
  # and kernel/rendered.nix holds them equal.
  # Literal file paths, so deslop can resolve each one.
  fuelSkills = {
    engineer = ./skills/custom/engineer/SKILL.md;
    "10x" = ./skills/custom/10x-engineer/SKILL.md;
    architect = ./skills/custom/architect/SKILL.md;
    upgrader = ./skills/custom/upgrader/SKILL.md;
    fleet = ./skills/custom/chief/SKILL.md;
    review-lead = ./roles/review-lead/role.md;
    researcher = ./roles/researcher/role.md;
    refactorer = ./roles/refactorer/role.md;
  };
  sectionsLib = import ./lib/passes/sections.nix {
    inherit pkgs lib;
    roots = [
      ./roles
      ./skills
      ./instructions
      ./profiles
      ./flows/steps.nix
    ];
    allowed = [ ];
  };
  # Each profile's readers may read base's skills and its own. The shared
  # prose runs in every flavor, so it is base's reader: its fragments,
  # topics/coding.md's source included, live under these folders.
  skillReadsLib = import ./lib/passes/skill-reads.nix {
    inherit pkgs lib;
    profiles = lib.mapAttrsToList (
      name: profile:
      let
        dirs = map (skill: skills.all.${skill});
        own = lib.subtractLists profiles.base.skills profile.skills;
        inherit (profile.instructions) forAll forLead forRole;
      in
      {
        profile = name;
        installed = profiles.base.skills ++ own;
        readers =
          if name == "base" then
            [
              ./instructions
              ./roles
              ./flows
            ]
            ++ dirs profile.skills
          else
            map (fragment: fragment.file) (forAll ++ forLead ++ forRole) ++ dirs own;
      }
    ) profiles;
  };
  glossaryLib = import ./lib/passes/glossary.nix {
    inherit pkgs lib;
    file = ./instructions/topics/glossary.md;
    # The terms briefs and flows use without saying what they mean.
    seeds = [
      "brief"
      "slice"
      "pick"
      "gather"
      "packet"
      "R0"
      "V0"
      "S0"
      "hand-back"
      "line 1"
      "caller"
      "step"
      "run"
      "lead"
      "finding"
      "tier"
      "profile"
    ];
  };
  ownedLib =
    let
      inherit (guards) limits;
      # Each rule's fingerprint phrases, named once for its rule and its
      # allowlist entries; the guard limits' phrases follow limits.nix.
      phrase = {
        handbackWords = "about 250 words";
        handbackCap = "never over 300";
        checkHandback = "past about ${toString (limits.checkHandbackTokens / 1000)}k tokens";
        longCheck = "over about ${toString limits.longCheckMinutes} minutes";
        gitShow = "`git show <ref>:";
        readCap = "up to ${toString (limits.readBytes / 1024)}KB";
        pathRules = "path-scoped rules load";
        seam = "hypothetical seam";
        finishing = "Passing tests is not done";
        recordGap = "state record gap";
        ciWait = "`pr-ci-wait <url>`";
        blocksMerge = "blocks the merge";
        fakeProof = "fake proof";
        delegated = "delegated";
        repoRules = "ours fill the gaps";
        batching = "parallel tool calls";
        contextBudget = "the budget the context guard names";
        blockOrder = "What, Approach, Risks, Key acceptance criteria, Trade-offs, Known gaps";
        noneMeans = "I looked and found none";
        replayTest = "replay it in their head";
      };
    in
    import ./lib/passes/owned.nix {
      inherit pkgs lib;
      roots = [
        ./skills/custom
        ./roles
        ./instructions
        ./profiles
      ];
      code = [ state.shippedCode ];
      rules = [
        {
          owner = ./roles/shared/common.md;
          phrases = [
            phrase.handbackWords
            phrase.handbackCap
            phrase.contextBudget
          ];
        }
        {
          owner = ./instructions/topics/checks.md;
          phrases = [
            phrase.checkHandback
            phrase.longCheck
          ];
        }
        {
          owner = ./instructions/topics/engineering.md;
          phrases = [
            phrase.gitShow
            phrase.readCap
          ];
        }
        {
          owner = ./instructions/topics/path-rules.md;
          phrases = [ phrase.pathRules ];
        }
        {
          owner = ./instructions/topics/structure.md;
          phrases = [ phrase.seam ];
        }
        {
          owner = ./instructions/topics/coding.md;
          phrases = [ phrase.finishing ];
        }
        {
          owner = ./instructions/topics/state-lead.md;
          phrases = [ phrase.recordGap ];
        }
        {
          owner = ./instructions/lead.md;
          phrases = [ phrase.ciWait ];
        }
        {
          owner = ./instructions/agent.md;
          phrases = [
            phrase.repoRules
            phrase.batching
          ];
        }
        {
          owner = ./roles/shared/bar.md;
          phrases = [
            phrase.blocksMerge
            phrase.fakeProof
          ];
        }
        {
          owner = ./skills/custom/presenting/SKILL.md;
          phrases = [
            phrase.blockOrder
            phrase.noneMeans
            phrase.replayTest
          ];
        }
        {
          # #360's no_delegated_word, law Principal-blind: a flow never
          # branches on who started its run, so neither the kernel nor the
          # text that drives it names a delegated mode.
          owner = null;
          phrases = [ phrase.delegated ];
        }
      ];
      allowed = [ ];
    };
  budget = import ./lib/passes/budget.nix {
    inherit pkgs lib roles;
    inherit (instructionsLib) renderRole roleStart empty;
    skills = skills.all;
  };

  topic =
    file:
    mkFragment {
      layer = "topic";
      inherit file;
    };
  # Copied alone, else the path would hold the whole repository's source.
  engineeringTests = builtins.path {
    path = ./instructions/topics/engineering/tests.md;
    name = "engineering-tests.md";
  };
  # The lead's topics are the engineer role's, so the two lists cannot drift.
  topics = lib.filter (fragment: fragment.layer == "topic") roles.engineer.instructions;

  skills = import ./skills { inherit pkgs lib externalSrcs; };
  roleLib = import ./lib/role.nix {
    inherit pkgs lib;
    skillNames = skills.names;
  };
  # The deep-security references, rendered once for the step table and the
  # blockers reviewer's instructions.
  deepSecurity = import ./skills/custom/deep-security/references.nix { inherit lib; };
  flows = import ./flows {
    inherit pkgs lib;
    securityReferences = deepSecurity.lines;
  };
  # A grep -E pattern for a path into the user's ~/.claude: the home directory
  # in any spelling, then `.claude` not followed by a name character, `-` or
  # `.`, so `.claude-kategory`, `.claude.json` and a project's own `.claude/`
  # do not match. Wider than any rewrite of those paths, so a form the rewrite
  # misses still hits.
  homePathPattern = ''(~|HOME\}?|home\(\))[]/", ]{1,5}\.claude([^-.[:alnum:]_]|$)'';
  # A check's shell function: `none <msg> <grep|rg> <args>` fails with <msg>
  # when the search prints a match. grep and rg exit 1 on no match and 2 on
  # an error, which must not pass either.
  noneSh = ''none() { msg=$1; shift; "$@" >&2 && { echo "$msg" >&2; exit 1; }; [ $? -eq 1 ] || exit 2; }'';
  deriveLib = import ./lib/derive.nix {
    inherit pkgs lib;
    inherit (roleLib) capabilities;
  };
  # The instruction fragments a step's `prose` names (flows/steps.nix).
  prose = {
    "shared/bar.md" = mkFragment {
      layer = "role";
      file = ./roles/shared/bar.md;
    };
    "shared/blockers.md" = mkFragment {
      layer = "role";
      file = ./roles/shared/blockers.md;
    };
    # Rendered from references.nix, the list's one source. When to read each is
    # step 1 of the role's Steps.
    "blockers-reviewer/deep-security.md" = mkFragment {
      layer = "role";
      source = ./skills/custom/deep-security/references.nix;
      file = "${pkgs.writeText "deep-security.md" ''
        ## Deep-security references

        For DEEP only, each with its "read when":

        ${lib.concatStringsSep "\n" deepSecurity.lines}
      ''}";
    };
    # Built, not written: the folder is the drawn olog's store path. Its two
    # sources are `standing` texts below.
    "category-theorist/example.md" = mkFragment {
      layer = "role";
      source = ./default.nix;
      file = "${pkgs.writeText "example.md" ''
        The shipped example: `${olog.example}`, a folder with `olog.d2`,
        `equations.tex` and `olog.png`.
      ''}";
    };
    "shared/data-model.md" = mkFragment {
      layer = "role";
      file = ./roles/shared/data-model.md;
    };
    "shared/regressions.md" = mkFragment {
      layer = "role";
      file = ./roles/shared/regressions.md;
    };
    "shared/building.md" = mkFragment {
      layer = "role";
      file = ./roles/shared/building.md;
    };
    "shared/researching.md" = mkFragment {
      layer = "role";
      file = ./roles/shared/researching.md;
    };
    "shared/report-limit.md" = mkFragment {
      layer = "role";
      file = ./roles/shared/report-limit.md;
    };
    "topics/checks.md" = topic ./instructions/topics/checks.md;
    # replaceVars fails the build on a placeholder left over. A string, not the
    # derivation: the checks deepSeq every fragment, and deepSeq on a derivation
    # walks all of nixpkgs.
    "topics/coding.md" = mkFragment {
      layer = "topic";
      file = "${pkgs.replaceVars ./instructions/topics/coding.md { tests = engineeringTests; }}";
      source = ./instructions/topics/coding.md;
    };
    "topics/engineering.md" = topic ./instructions/topics/engineering.md;
    "topics/fuel.md" = topic ./instructions/topics/fuel.md;
    "topics/fuel-lead.md" = topic ./instructions/topics/fuel-lead.md;
    "topics/glossary.md" = topic ./instructions/topics/glossary.md;
    "topics/path-rules.md" = topic ./instructions/topics/path-rules.md;
    "topics/state-lead.md" = topic ./instructions/topics/state-lead.md;
    "topics/structure.md" = topic ./instructions/topics/structure.md;
  };
  roles = import ./roles {
    inherit lib mkFragment prose;
    inherit (roleLib) mkRole discover;
    derived = deriveLib.derive flows.table;
  };
  # The names of the roles whose derived capabilities hold `capability`.
  withCapability =
    capability: lib.attrNames (lib.filterAttrs (_: role: lib.elem capability role.capabilities) roles);
  # Each role's family, as the kernel reads it (lib/role.nix's `families`).
  families = roleLib.families roles;
  # `ctx`: the review diff in a cached folder, on PATH in every session.
  ctx = import ./ctx { inherit pkgs; };
  # `state` and `state-hook`: the flows' event log, advice and hooks (the
  # kernel), on PATH beside `ctx`.
  state = import ../kernel {
    inherit pkgs haskell ctx;
    inherit (flows) steps;
    roles = pkgs.writeText "roles.json" (builtins.toJSON families);
    vocabulary = ./hooks/vocabulary.json;
    contextLimits = ./hooks/context.json;
    upgraderSkill = ./skills/custom/upgrader;
    chiefSkill = ./skills/custom/chief;
  };
  # `vale-house`: vale with the house style for agent prose, on PATH beside `ctx`.
  vale-house = import ./vale { inherit pkgs; };
  # `pr-ci-wait`: the lead's CI wait on a PR, on PATH beside `ctx`.
  pr-ci-wait = import ./pr-ci-wait { inherit pkgs shellCheck; };
  # The folder table plus the `local` and `factory` slots, each the fold of the
  # caller's list or of none: every reader here and in each agent program sees
  # the same profiles.
  profiles =
    let
      folders = import ./profiles {
        inherit (profileLib) mkProfile;
        inherit
          lib
          mkFragment
          mkInstructions
          topics
          qa
          ctx
          state
          vale-house
          pr-ci-wait
          olog
          ;
        inherit (pkgs) ast-grep;
      };
      # The valid slots and their default lists.
      slots = {
        local = [ ];
        factory = [ ];
      };
      unknown = lib.subtractLists (lib.attrNames slots) (lib.attrNames givenProfiles);
    in
    lib.throwIfNot (unknown == [ ]) "agents: unknown profiles key(s) ${toString unknown}" (
      folders // lib.mapAttrs (_: profileLib.fold) (slots // givenProfiles)
    );

  # Each role that leads a flow, by name, to the lead's render beside its own:
  # what a root session running as that role reads on top of its role's
  # render. Not every lead is a role: `10x` and `architect` have no record.
  renderLeadByRole =
    instructions:
    lib.mapAttrs (
      _: role: instructionsLib.renderLeadBeside instructions role.instructions
    ) flowLeadRoles;
  flowLeadRoles = lib.getAttrs (lib.intersectLists (lib.attrValues flows.leads) (lib.attrNames roles)) roles;

  homes = {
    chief = ./instructions/homes/chief.md;
    admin = ./instructions/homes/admin.md;
  };

  manifestLib = import ./lib/manifest.nix {
    inherit pkgs lib roles;
    instructions = instructionsLib;
    leadRoles = flowLeadRoles;
    skills = skills.all;
    headless = profiles.headless.instructions;
    standing = [
      {
        source = ./flows/steps.nix;
        file = pkgs.writeText "step-texts.json" (builtins.toJSON stepTexts);
        kind = "table";
      }
      {
        source = ./roles/default.nix;
        file = pkgs.writeText "role-descriptions.json" (
          builtins.toJSON (lib.mapAttrs (_: role: role.description) roles)
        );
        kind = "table";
      }
      {
        # coding.md names its store path.
        source = ./instructions/topics/engineering/tests.md;
        file = engineeringTests;
        kind = "markdown";
      }
      {
        # `remote`, which a backend's hook prints.
        source = ./instructions/remote.md;
        file = ./instructions/remote.md;
        kind = "markdown";
      }
    ]
    # `homes`, which a backend's factory writes.
    ++ map (text: {
      source = text;
      file = text;
      kind = "markdown";
    }) (lib.attrValues homes)
    # category-theorist/example.md names their folder.
    ++
      map
        (name: {
          source = "${toString olog.example.source}/${name}";
          file = "${olog.example}/${name}";
          kind = "markdown";
        })
        [
          "olog.d2"
          "equations.tex"
        ];
  };
  # Each text of a flow step the kernel prints, as `<step>.<field>`.
  stepTexts = lib.concatMapAttrs (
    step: row:
    lib.concatMapAttrs
      (field: text: {
        "${step}.${field}" = lib.concatStringsSep "\n" (lib.toList text);
      })
      (
        lib.intersectAttrs {
          task = null;
          lead = null;
          references = null;
        } row
      )
  ) flows.table.steps;

  # Law, per row: a role's render holds `file` exactly once if the role is in
  # `holders`, else not at all, and the lead's render (the main session) holds
  # it once iff `lead`. A lead role's render and its lead file together hold it
  # once if either does. The base profile is in every setup, and no other
  # profile lists these files.
  holdsCheck =
    let
      inherit (profiles.base) instructions;
      roleNames = lib.attrNames roles;
      leads = withCapability "delegate";
      table = [
        {
          file = ./roles/shared/common.md;
          holders = roleNames;
          lead = false;
        }
        {
          file = ./instructions/topics/glossary.md;
          holders = leads;
          lead = true;
        }
        {
          file = ./instructions/topics/checks.md;
          holders = withCapability "edit" ++ leads ++ [ "checker" ];
          lead = true;
        }
        {
          file = ./instructions/topics/fuel.md;
          holders = lib.intersectLists (lib.attrNames fuelSkills) roleNames;
          lead = true;
        }
      ];
      held = file: files: lib.count (held: toString held == toString file) files;
      expected = holds: if holds then 1 else 0;
      wrongIn =
        {
          file,
          holders,
          lead,
        }:
        lib.attrNames (
          lib.filterAttrs (
            name: role:
            held file (instructionsLib.renderRole instructions role.instructions)
            != expected (lib.elem name holders)
          ) roles
        )
        ++ lib.optional (held file (instructionsLib.renderLead instructions) != expected lead) "the lead"
        # A root session running as a lead role reads both its role's render
        # and its lead file: one copy of each file either holds.
        ++ lib.mapAttrsToList (name: _: "${name} as the lead") (
          lib.filterAttrs (
            name: leadFile:
            held file (instructionsLib.renderRole instructions roles.${name}.instructions ++ leadFile)
            != expected (lead || lib.elem name holders)
          ) (renderLeadByRole instructions)
        );
      wrong = lib.concatMap (row: map (who: "${baseNameOf row.file} in ${who}") (wrongIn row)) table;
    in
    assert lib.assertMsg (
      wrong == [ ]
    ) "holds: a render holds a file a wrong number of times: ${lib.concatStringsSep ", " wrong}";
    pkgs.writeText "holds-check" "";

  # A folded profile narrowed to what this host can run: servers whose secrets it
  # lacks dropped, secret names resolved to their paths. Its hook files become
  # each event's hooks in the order they run, seeing those secret files.
  forHost =
    profile:
    let
      secretFiles = mcpLib.provided secrets profile.secretFiles;
    in
    profile
    // {
      inherit secretFiles;
      mcp = mcpLib.availableServers secrets profile.mcp;
      hooks = hooks.eval { inherit secretFiles; } profile.hooks;
    };
in
{
  # The profiles, by name: the vendor-free part of each setup. A harness lists
  # the ones a setup gets and folds them with `fold`.
  #
  # Their instructions are only the content, rendered with `renderLead` and
  # `renderRole`. This layer deliberately knows nothing about where any agent
  # expects to find them, because the agents disagree on the file name and its
  # directory. Teaching this file one convention would make the shared layer
  # agent-shaped. Each agent program installs the path its own way instead. See
  # docs/adr/0011-agent-compiler.md.
  inherit profiles;
  inherit (instructionsLib) renderLead renderRole;
  inherit renderLeadByRole;
  # What an agent is told when its user drives it from a phone, a path. In no
  # profile: only the backend knows how the session was started.
  remote = ./instructions/remote.md;
  # The instructions in the home of each of the product's own agents, as paths.
  inherit homes;

  # What a role starts with, its texts then its preloaded skills, for a backend
  # that writes both into one file.
  inherit (instructionsLib) roleStart;

  # `manifest [ flavors ... ]`: which texts exist, which agent gets which, and
  # which files each flavor installs. `holds` builds what a backend says of
  # each file it installs. See lib/manifest.nix.
  inherit (manifestLib) manifest holds;

  # What a host builds its own profile with, for the `profiles` argument:
  # `mkProfile (import ./profile.nix { inherit mkFragment mkInstructions; })`.
  # mkProfile checks skills against this catalog.
  inherit (profileLib) mkProfile;
  inherit mkFragment mkInstructions;

  # Profiles appended in order, refused if the result still holds a duplicate,
  # then narrowed to this host's secrets: `mcp` and `secretFiles` hold paths,
  # `hooks` each event's hooks in order.
  fold = selected: forHost (dedupLib.dedup (profileLib.fold selected));

  # The skill catalog. Agent-agnostic because SKILL.md is a shared format.
  inherit skills;

  # The `ctx`, `state` and `vale-house` commands, the ones the base profile's
  # runtime puts on PATH. The home profile installs `state` too, for any shell,
  # and the dev shell `vale-house`.
  inherit ctx state vale-house;

  # The kernel's dev shell, runners and checks, its test suite's among them:
  # tools/haskell's mkPackage. The haskell tech checks build them.
  kernelDev = state.tooling;

  # The guards as they deploy, for the tests to run (hooks/guards).
  guards = {
    inherit (guards)
      read
      wait
      secret
      context
      sources
      ;
  };

  # The hooks a folded profile carries, for a backend: the `vocabulary` it maps,
  # the `manifest` its adapter hands the dispatcher, and that dispatcher, the
  # Python `module` agent_hook. See hooks/default.nix.
  hooks = { inherit (hooks) vocabulary manifest module; };

  # The subagent roles, by name, as records. Each agent program renders them its
  # own way.
  inherit roles;
  # Each flow by its wire name, and the role that leads it. Not every lead is a
  # role: `10x` and `architect` have no record in `roles`.
  inherit (flows) leads;
  # Each Fuel role's file, every lead's among them: its folder is the name the
  # skill or role installs under.
  inherit fuelSkills;

  # What one setup places under $HOME, target path -> store path, combined
  # only through this fold: two sources for one target throw. See
  # lib/targets.nix.
  foldTargets = targets.fold;

  # The size budget every agent program shares: `sizes` to measure and their
  # `ceilings`. See lib/passes/budget.nix.
  inherit budget;

  # A grep -E pattern a path into the user's ~/.claude hits, for a backend
  # whose files live elsewhere to prove none is left: see `homePathPattern`.
  inherit homePathPattern;

  # A valid role.md full of code fence edge cases, for any reader of headings to
  # prove it skips the fenced ones as `partsOf` does.
  fenceFixture = ./lib/fixtures/fences.md;

  # Every build-time check over shared agent config, wired into `nix flake check`
  # as `checks.agents`.
  check = pkgs.linkFarm "agents-check" [
    {
      name = "skills";
      path = skills.check;
    }
    {
      # This repository's own skills: Claude Code loads them from the checkout,
      # so no install builds them.
      name = "repo-skills";
      path = skills.mkCheck (
        lib.mapAttrs (name: _: ../.claude/skills + "/${name}") (
          lib.filterAttrs (_: type: type == "directory") (builtins.readDir ../.claude/skills)
        )
      );
    }
    {
      name = "instructions";
      path = instructionsLib.check;
    }
    {
      name = "profiles";
      # Packages are left out: deepSeq on a derivation walks all of nixpkgs.
      path = builtins.deepSeq (lib.mapAttrs (
        _: profile: removeAttrs profile [ "runtime" ]
      ) profiles) profileLib.check;
    }
    {
      name = "dedup";
      path = dedupLib.check;
    }
    {
      name = "holds";
      path = holdsCheck;
    }
    {
      name = "modes";
      path = modesLib.check;
    }
    {
      name = "sections";
      path = sectionsLib.check;
    }
    {
      name = "skill-reads";
      path = skillReadsLib.check;
    }
    {
      name = "glossary";
      path = glossaryLib.check;
    }
    {
      name = "owned";
      path = ownedLib.check;
    }
    {
      name = "mcp";
      path = mcpLib.check;
    }
    {
      name = "targets";
      path = targets.check;
    }
    {
      name = "manifest";
      path = manifestLib.check;
    }
    {
      name = "hooks";
      path = hooks.check;
    }
    {
      name = "roles";
      path = builtins.deepSeq roles (roleLib.check ./roles);
    }
    {
      name = "flows";
      path = flows.check;
    }
    {
      name = "deep-security-references";
      path = deepSecurity.check;
    }
    {
      # The blockers reviewer's render lists the references, common-attacks
      # first; no other role's does. A verifier's stand in its brief.
      name = "deep-security-instructions";
      path =
        let
          files =
            roles':
            lib.concatMapStringsSep " " (file: "${file}") (
              lib.concatMap (role: instructionsLib.renderRole profiles.base.instructions role.instructions) (
                lib.attrValues roles'
              )
            );
          references = pkgs.writeText "deep-security-lines" (lib.concatLines deepSecurity.lines);
        in
        pkgs.runCommand "deep-security-instructions" { } ''
          ${noneSh}
          cat ${files { inherit (roles) blockers-reviewer; }} \
            | grep -E '^- /nix/store/[^ ]+\.md - ' > listed || true
          diff ${references} listed \
            || { echo "deep-security: the blockers reviewer's list differs from references.nix" >&2; exit 1; }
          head -n1 listed | grep -Eq 'common-attacks\.md - always, first$' \
            || { echo "deep-security: common-attacks is not the first reference" >&2; exit 1; }
          none "deep-security: another role's instructions list the references above" \
            grep -hFxf ${references} ${files (removeAttrs roles [ "blockers-reviewer" ])}
          touch "$out"
        '';
    }
    {
      name = "vale";
      path = vale-house.check;
    }
    {
      # The posted review's goldens pass the house style. `failglob`: vale
      # lints a missing path as literal text and passes.
      name = "review-goldens";
      path =
        pkgs.runCommand "review-goldens"
          {
            nativeBuildInputs = [ vale-house ];
          }
          ''
            shopt -s failglob
            vale-house ${state.reviewGoldens}/*.md
            touch "$out"
          '';
    }
    {
      name = "derived-roles";
      path = deriveLib.check {
        inherit (flows) table;
        inherit roles prose;
        golden = import ./roles/golden.nix;
      };
    }
    {
      name = "rendered";
      path = state.rendered {
        inherit pkgs state fuelSkills;
        inherit (flows) leads;
        engineer = ./skills/custom/engineer;
        tenX = ./skills/custom/10x-engineer;
        architect = ./skills/custom/architect;
        agent = ./instructions/agent.md;
        bar = ./roles/shared/bar.md;
        flows = ../docs/harness/FLOWS.md;
      };
    }
    {
      # The families reach `state` with no environment of the caller's, as a
      # hook, a sandbox or a dry run calls it: `state roles` lists each.
      name = "state-roles";
      path = pkgs.runCommand "state-roles" { } ''
        env -i ${state}/bin/state roles > listed
        ${lib.concatStrings (
          lib.mapAttrsToList (name: family: ''
            grep -Fxq ${lib.escapeShellArg "${name} ${family}"} listed \
              || { echo "state roles lacks ${name} ${family}:" >&2; cat listed >&2; exit 1; }
          '') families
        )}
        touch "$out"
      '';
    }
    {
      # The kernel prints no ~/.claude path: what it prints never passes
      # through a backend's relocate.sh. Each fixture line must hit, or must
      # miss, `homePathPattern`. grep exits 1 on no line and 2 on an error,
      # which must not pass.
      name = "home-paths";
      path =
        let
          pattern = lib.escapeShellArg homePathPattern;
          hits = builtins.toFile "home-path-hits" (
            lib.concatLines [
              "read ~/.claude/skills/x/SKILL.md"
              "cat $HOME/.claude/agents/y.md"
              "cat \${HOME}/.claude/skills/x/SKILL.md"
              ''root = Path.home() / ".claude" / "projects"''
              ''root = os.path.join(os.environ["HOME"], ".claude", "projects")''
              "the dir ~/.claude"
            ]
          );
          misses = builtins.toFile "home-path-misses" (
            lib.concatLines [
              "see .claude/rules/x.md"
              "the login in ~/.claude.json"
              "read ~/.claude-kategory/skills/x/SKILL.md"
              "cat $HOME/.claude-kategory/agents/y.md"
              ''root = Path.home() / ".claude-kategory"''
              "a worktree in /repo/.claude/worktrees/w"
            ]
          );
        in
        pkgs.runCommand "home-paths" { } ''
          ${noneSh}
          none "home-paths: the lines above miss the home path pattern" grep -vE ${pattern} ${hits}
          none "home-paths: the lines above hit the home path pattern" grep -E ${pattern} ${misses}
          none "home-paths: the kernel prints the ~/.claude paths above" grep -rnoIE ${pattern} ${flows.steps} ${state.shippedCode} ${state.hooks}
          touch "$out"
        '';
    }
    {
      # Every `state note ...` or `state artifact ...` example in a code span
      # passes --tier, so an agent copying it never logs an untiered item. A
      # bare name (`state artifact`, `state note|ask`) has no argument and
      # misses. Multiline (-U), so a span wrapped onto the next line counts.
      name = "tier-examples";
      path = pkgs.runCommand "tier-examples" { nativeBuildInputs = [ pkgs.ripgrep ]; } ''
        ${noneSh}
        none "tier-examples: add --tier to the examples above" \
          rg -nUP '`state (note|artifact)\s((?!--tier)[^`])*`' ${./skills} ${./instructions} ${./roles} ${./flows}
        touch "$out"
      '';
    }
    {
      # A placeholder secret that unlocks nothing is not a finding
      # (shared/blockers.md, Hard-coded credentials). "even when the value
      # looks fake" made reviewers block on test fixtures. Pins wording only.
      name = "fake-secret-rule";
      path = pkgs.runCommand "fake-secret-rule" { nativeBuildInputs = [ pkgs.ripgrep ]; } ''
        ${noneSh}
        none "fake-secret-rule: a placeholder secret is dropped, not reported" \
          rg -nUiP 'even\s+(when|if)\s+the\s+value\s+looks\s+fake' ${./roles} ${./instructions} ${./skills}
        touch "$out"
      '';
    }
  ];
}
