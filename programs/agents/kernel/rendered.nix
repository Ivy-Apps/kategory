# The blocks the skills paste from `state render` (#360, "Rendered and checked
# in"), held equal to what the built `state` prints, so the text cannot drift
# from what the kernel does. A Nix check rather than a case in the kernel's
# suite: the suite runs in the package's build, so reading the skill text there
# would rebuild the installed `state` on every prose edit.
#
# A table or quoted block must stand alone: blank lines around it, so a row
# added or dropped beside it fails too. An init line sits inline in a
# sentence, so it need only appear as a whole code span.
{
  pkgs,
  state,
  # The checked-in files that paste a block.
  engineer,
  tenX,
  architect,
  # Each Fuel role's SKILL.md or role.md, by role: it pastes the role's rows
  # when the kernel renders them as a table, and a lead's file its flow's
  # states and init line.
  fuelSkills,
  # Each flow by its wire name, and the role that leads it.
  leads,
  # The instructions every agent loads.
  agent,
  # The bar every review role judges at, which pastes a reviewer's hand-back block.
  bar,
  # The harness docs' flow page, which embeds each flow's diagram.
  flows,
}:
pkgs.runCommand "agents-rendered" { nativeBuildInputs = [ state ]; } ''
  fail() { echo "$1 drifted from \`state render $2\`; paste this:" >&2; cat "$3" >&2; exit 1; }

  # Exactly the rendered lines, between blank lines (or the file's start or end).
  block() {
    state render $2 > rendered
    text=$'\n\n'"$(cat "$1")"$'\n\n'
    want=$'\n\n'"$(cat rendered)"$'\n\n'
    [[ $text == *"$want"* ]] || fail "$1" "$2" rendered
  }

  # The rendered line as a whole code span, anywhere in the file.
  inline() {
    state render $2 > rendered
    grep -Fq -- "\`$(cat rendered)\`" "$1" || fail "$1" "$2" rendered
  }

  block ${engineer}/SKILL.md hooks
  block ${tenX}/SKILL.md hooks
  block ${architect}/SKILL.md hooks
  block ${fuelSkills.upgrader} hooks
  block ${engineer}/references/blockers.md stop-rule
  block ${engineer}/references/blockers.md plan-wrong
  block ${engineer}/references/blockers.md kinds
  block ${tenX}/SKILL.md kinds
  # A role's rows as the kernel serves them. A render holding a table is
  # pasted; any other says `state next` prints the rows at the run's Fuel,
  # so the file holds no Fuel table to drift.
  fuelRows() {
    state render fuel --role "$2" > rendered
    if grep -q '^|' rendered; then
      block "$1" "fuel --role $2"
    elif grep -q '^| Step |' "$1"; then
      echo "$1 holds a Fuel table, but \`state render fuel --role $2\` prints none:" >&2
      cat rendered >&2
      exit 1
    fi
  }

  ${pkgs.lib.concatLines (
    pkgs.lib.mapAttrsToList (role: skill: "fuelRows ${skill} ${role}") fuelSkills
  )}
  block ${agent} gaps
  block ${bar} review-handback
  block ${bar} severity-caps
  ${pkgs.lib.concatLines (
    pkgs.lib.mapAttrsToList (flow: role: ''
      block ${fuelSkills.${role}} "states --flow ${flow}"
      inline ${fuelSkills.${role}} "init --flow ${flow}"
      block ${flows} "mermaid --flow ${flow}"
    '') leads
  )}
  touch "$out"
''
