# What each role may do: its capabilities, skills and operations.
# lib/derive.nix's derivation must equal these records, so a change here is a
# reviewed change to what a role may do. The texts a role gets are pinned in
# apps/agent-context/contexts.lock, by the check `agent-context`.
{
  align-plan = {
    capabilities = [
      "read"
      "shell"
    ];
    skills = [ ];
    operations = [ ];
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
  };
  checker = {
    capabilities = [
      "read"
      "shell"
    ];
    skills = [ ];
    operations = [ ];
  };
  ci-fixer = {
    capabilities = [
      "read"
      "edit"
      "shell"
    ];
    skills = [ ];
    operations = [ ];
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
  };
  fixer = {
    capabilities = [
      "read"
      "edit"
      "shell"
    ];
    skills = [ ];
    operations = [ ];
  };
  implementer = {
    capabilities = [
      "read"
      "edit"
      "shell"
    ];
    skills = [ ];
    operations = [ ];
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
  };
  qa-planner = {
    capabilities = [
      "read"
      "shell"
      "web"
    ];
    skills = [ ];
    operations = [ ];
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
  };
  refactorer = {
    capabilities = [
      "read"
      "edit"
      "shell"
    ];
    skills = [ ];
    operations = [ ];
  };
  researcher = {
    capabilities = [
      "read"
      "shell"
      "web"
    ];
    skills = [ ];
    operations = [ ];
  };
  reviewer = {
    capabilities = [
      "read"
      "shell"
    ];
    skills = [ ];
    operations = [ ];
  };
  verifier = {
    capabilities = [
      "read"
      "shell"
    ];
    skills = [ ];
    operations = [ ];
  };
  requirement-reviewer = {
    capabilities = [
      "read"
      "shell"
    ];
    skills = [ ];
    operations = [ ];
  };
  skill-dry-run = {
    capabilities = [
      "read"
      "shell"
    ];
    skills = [ ];
    operations = [ ];
  };
  tenx-audit = {
    capabilities = [
      "read"
      "shell"
    ];
    skills = [ ];
    operations = [ ];
  };
  qa-evidence = {
    capabilities = [
      "read"
      "shell"
    ];
    skills = [ ];
    operations = [ ];
  };
  blockers-reviewer = {
    capabilities = [
      "read"
      "shell"
    ];
    skills = [ ];
    operations = [ ];
  };
  regressions-reviewer = {
    capabilities = [
      "read"
      "shell"
    ];
    skills = [ ];
    operations = [ ];
  };
  house-rules-reviewer = {
    capabilities = [
      "read"
      "shell"
    ];
    skills = [ ];
    operations = [ ];
  };
  data-model-reviewer = {
    capabilities = [
      "read"
      "shell"
    ];
    skills = [ ];
    operations = [ ];
  };
  tests-reviewer = {
    capabilities = [
      "read"
      "shell"
    ];
    skills = [ ];
    operations = [ ];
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
  };
  second-opinion = {
    capabilities = [ "read" ];
    skills = [ ];
    operations = [ ];
  };
  simplify-plan = {
    capabilities = [
      "read"
      "shell"
      "web"
    ];
    skills = [ ];
    operations = [ ];
  };
  skeptic = {
    capabilities = [
      "read"
      "shell"
      "web"
    ];
    skills = [ ];
    operations = [ ];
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
  };
  standards-plan = {
    capabilities = [
      "read"
      "shell"
      "web"
    ];
    skills = [ ];
    operations = [ ];
  };
  generalizer = {
    capabilities = [
      "read"
      "shell"
      "web"
    ];
    skills = [ ];
    operations = [ ];
  };
}
