{ role }:
{
  description = "Checks one group of a pr-review's kept findings against the code at the PR's head: proves, disproves or leaves each unproven. Changes nothing.";
  instructions = [ (role ./role.md) ];
}
