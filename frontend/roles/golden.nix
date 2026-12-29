# The role records as they were written by hand before stage A (#360 call
# 17), plus their `operations` and the roles added since: lib/derive.nix's
# derivation must equal them. A change here is a reviewed change to what a
# role may do.
{
  align-plan = {
    capabilities = [
      "read"
      "shell"
    ];
    skills = [ ];
    operations = [ ];
    prose = [
      "topics/engineering.md"
    ];
  };
  category-theorist = {
    capabilities = [
      "read"
      "edit"
      "shell"
      "web"
    ];
    skills = [ ];
    operations = [ ];
    prose = [
      "category-theorist/example.md"
      "topics/engineering.md"
      "topics/checks.md"
    ];
  };
  checker = {
    capabilities = [
      "read"
      "shell"
    ];
    skills = [ ];
    operations = [ ];
    prose = [ "topics/checks.md" ];
  };
  ci-fixer = {
    capabilities = [
      "read"
      "edit"
      "shell"
    ];
    skills = [ ];
    operations = [ ];
    prose = [
      "shared/building.md"
      "topics/engineering.md"
      "topics/checks.md"
    ];
  };
  engineer = {
    capabilities = [
      "read"
      "edit"
      "shell"
      "delegate"
    ];
    skills = [ "engineer" ];
    operations = [
      "ask"
      "await"
      "notify"
      "spawn:align-plan"
      "spawn:checker"
      "spawn:ci-fixer"
      "spawn:fixer"
      "spawn:generalizer"
      "spawn:implementer"
      "spawn:pr-describer"
      "spawn:pr-simplifier"
      "spawn:pr-visualizer"
      "spawn:refactorer"
      "spawn:researcher"
      "spawn:review-lead"
      "spawn:simplify-plan"
      "spawn:standards-plan"
    ];
    prose = [
      "topics/engineering.md"
      "topics/glossary.md"
      "topics/checks.md"
      "topics/fuel.md"
      "topics/fuel-lead.md"
      "topics/state-lead.md"
    ];
  };
  fixer = {
    capabilities = [
      "read"
      "edit"
      "shell"
    ];
    skills = [ ];
    operations = [ ];
    prose = [
      "shared/building.md"
      "topics/engineering.md"
      "topics/checks.md"
    ];
  };
  implementer = {
    capabilities = [
      "read"
      "edit"
      "shell"
    ];
    skills = [ ];
    operations = [ ];
    prose = [
      "shared/building.md"
      "topics/engineering.md"
      "topics/checks.md"
    ];
  };
  pr-describer = {
    capabilities = [
      "read"
      "edit"
      "shell"
    ];
    skills = [
      "presenting"
      "pr-description"
    ];
    operations = [ ];
    prose = [
      "shared/building.md"
      "topics/engineering.md"
      "topics/checks.md"
    ];
  };
  pr-simplifier = {
    capabilities = [
      "read"
      "edit"
      "shell"
    ];
    skills = [
      "presenting"
      "pr-description"
    ];
    operations = [ ];
    prose = [
      "shared/building.md"
      "topics/engineering.md"
      "topics/checks.md"
    ];
  };
  pr-visualizer = {
    capabilities = [
      "read"
      "edit"
      "shell"
    ];
    skills = [
      "presenting"
      "pr-description"
    ];
    operations = [ ];
    prose = [
      "shared/building.md"
      "topics/engineering.md"
      "topics/checks.md"
    ];
  };
  qa-planner = {
    capabilities = [
      "read"
      "shell"
      "web"
    ];
    skills = [ ];
    operations = [ ];
    prose = [
      "shared/researching.md"
      "topics/engineering.md"
    ];
  };
  qa-runner = {
    capabilities = [
      "read"
      "edit"
      "shell"
      "web"
    ];
    skills = [ ];
    operations = [ ];
    prose = [
      "topics/engineering.md"
      "topics/checks.md"
    ];
  };
  refactorer = {
    capabilities = [
      "read"
      "edit"
      "shell"
    ];
    skills = [ ];
    operations = [ ];
    prose = [
      "shared/building.md"
      "topics/engineering.md"
      "topics/checks.md"
      "topics/fuel.md"
    ];
  };
  researcher = {
    capabilities = [
      "read"
      "shell"
      "web"
    ];
    skills = [ ];
    operations = [ ];
    prose = [
      "shared/researching.md"
      "topics/engineering.md"
      "topics/fuel.md"
    ];
  };
  reviewer = {
    capabilities = [
      "read"
      "shell"
    ];
    skills = [ ];
    operations = [ ];
    prose = [
      "shared/bar.md"
      "topics/engineering.md"
    ];
  };
  verifier = {
    capabilities = [
      "read"
      "shell"
    ];
    skills = [ ];
    operations = [ ];
    prose = [
      "shared/bar.md"
      "topics/engineering.md"
    ];
  };
  requirement-reviewer = {
    capabilities = [
      "read"
      "shell"
    ];
    skills = [ ];
    operations = [ ];
    prose = [
      "shared/bar.md"
      "shared/regressions.md"
      "topics/engineering.md"
    ];
  };
  skill-dry-run = {
    capabilities = [
      "read"
      "shell"
    ];
    skills = [ ];
    operations = [ ];
    prose = [
      "topics/engineering.md"
    ];
  };
  tenx-audit = {
    capabilities = [
      "read"
      "shell"
    ];
    skills = [ ];
    operations = [ ];
    prose = [
      "topics/engineering.md"
    ];
  };
  qa-evidence = {
    capabilities = [
      "read"
      "shell"
    ];
    skills = [ ];
    operations = [ ];
    prose = [
      "topics/engineering.md"
    ];
  };
  blockers-reviewer = {
    capabilities = [
      "read"
      "shell"
    ];
    skills = [ ];
    operations = [ ];
    prose = [
      "shared/bar.md"
      "shared/blockers.md"
      "blockers-reviewer/deep-security.md"
      "topics/engineering.md"
    ];
  };
  regressions-reviewer = {
    capabilities = [
      "read"
      "shell"
    ];
    skills = [ ];
    operations = [ ];
    prose = [
      "shared/bar.md"
      "shared/regressions.md"
      "topics/engineering.md"
    ];
  };
  house-rules-reviewer = {
    capabilities = [
      "read"
      "shell"
    ];
    skills = [ ];
    operations = [ ];
    prose = [
      "shared/bar.md"
      "topics/engineering.md"
    ];
  };
  data-model-reviewer = {
    capabilities = [
      "read"
      "shell"
    ];
    skills = [ ];
    operations = [ ];
    prose = [
      "shared/bar.md"
      "shared/data-model.md"
      "topics/engineering.md"
    ];
  };
  tests-reviewer = {
    capabilities = [
      "read"
      "shell"
    ];
    skills = [ ];
    operations = [ ];
    prose = [
      "shared/bar.md"
      "topics/engineering.md"
    ];
  };
  review-lead = {
    capabilities = [
      "read"
      "shell"
      "delegate"
      "continueAgent"
    ];
    skills = [ ];
    operations = [
      "spawn:researcher"
      "spawn:reviewer"
      "spawn:verifier"
    ];
    prose = [
      "shared/bar.md"
      "shared/blockers.md"
      "shared/data-model.md"
      "topics/engineering.md"
      "topics/glossary.md"
      "topics/checks.md"
      "topics/fuel.md"
    ];
  };
  second-opinion = {
    capabilities = [ "read" ];
    skills = [ ];
    operations = [ ];
    prose = [ ];
  };
  simplify-plan = {
    capabilities = [
      "read"
      "shell"
      "web"
    ];
    skills = [ ];
    operations = [ ];
    prose = [
      "shared/researching.md"
      "topics/engineering.md"
    ];
  };
  skeptic = {
    capabilities = [
      "read"
      "shell"
      "web"
    ];
    skills = [ ];
    operations = [ ];
    prose = [
      "shared/researching.md"
      "topics/engineering.md"
    ];
  };
  spike = {
    capabilities = [
      "read"
      "edit"
      "shell"
      "web"
    ];
    skills = [ ];
    operations = [ ];
    prose = [
      "shared/researching.md"
      "topics/engineering.md"
      "topics/checks.md"
    ];
  };
  standards-plan = {
    capabilities = [
      "read"
      "shell"
      "web"
    ];
    skills = [ ];
    operations = [ ];
    prose = [
      "shared/researching.md"
      "topics/engineering.md"
    ];
  };
  generalizer = {
    capabilities = [
      "read"
      "shell"
      "web"
    ];
    skills = [ ];
    operations = [ ];
    prose = [
      "shared/researching.md"
      "topics/engineering.md"
    ];
  };
}
