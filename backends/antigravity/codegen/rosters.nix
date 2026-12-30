# Who may start whom. agy refuses a spawn the parent's `agents:` does not name,
# so this one function feeds both those lines and rosters.json.
{ lib }:

let
  # role -> { agents = the roles it may start; }, and the same for `lead`, the
  # session's own agent. It runs every flow and is no role, so it may start each.
  rosters =
    roles:
    lib.mapAttrs (parent: _: {
      agents = lib.filter (maySpawn roles parent) (lib.attrNames roles);
    }) roles
    // {
      lead.agents = lib.attrNames roles;
    };

  # An operation `spawn:<role>` allows that role and, where it heads a family,
  # the family's members. One that names a member allows that member alone.
  maySpawn =
    roles: parent: child:
    lib.any (
      operation: operation == "spawn:${child}" || operation == "spawn:${roles.${child}.family}"
    ) roles.${parent}.operations;

  # Laws, over the real roles and a made-up table: no real operation names a
  # member of another role's family.
  check =
    roles:
    let
      role = family: operations: { inherit family operations; };
      madeUp = {
        boss = role "boss" [
          "ask"
          "spawn:head"
          "spawn:other-member"
        ];
        head = role "head" [ ];
        head-member = role "head" [ ];
        other = role "other" [ "spawn:other" ];
        other-member = role "other" [ ];
      };
      # The other way round: from each operation to the roles it allows.
      allowed =
        table: parent:
        lib.concatMap (
          operation:
          let
            target = lib.removePrefix "spawn:" operation;
          in
          lib.optionals (lib.hasPrefix "spawn:" operation) (
            [ target ] ++ lib.attrNames (lib.filterAttrs (_: role: role.family == target) table)
          )
        ) table.${parent}.operations;
      agreesOn =
        table:
        lib.all (
          parent:
          lib.all (
            child:
            lib.assertMsg (
              maySpawn table parent child == lib.elem child (allowed table parent)
            ) "maySpawn: ${parent} and ${child} disagree with the operations"
          ) (lib.attrNames table)
        ) (lib.attrNames table);
      engineer = (rosters roles).engineer.agents;
    in
    assert agreesOn roles;
    assert agreesOn madeUp;
    assert lib.assertMsg (
      rosters madeUp == {
        lead.agents = [
          "boss"
          "head"
          "head-member"
          "other"
          "other-member"
        ];
        boss.agents = [
          "head"
          "head-member"
          "other-member"
        ];
        head.agents = [ ];
        head-member.agents = [ ];
        other.agents = [
          "other"
          "other-member"
        ];
        other-member.agents = [ ];
      }
    ) "rosters: not who the made-up table allows";
    assert lib.assertMsg (lib.elem "review-lead" engineer) "rosters: engineer cannot start review-lead";
    assert lib.assertMsg (lib.elem "spike" engineer) "rosters: engineer cannot start a spike";
    assert lib.assertMsg (!lib.elem "verifier" engineer) "rosters: engineer can start a verifier";
    true;
in
{
  inherit maySpawn rosters check;
}
