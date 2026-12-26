{ role }:
{
  description = "Writes the whole PR body (row R0) and fixes the final review's picked rows, at the engineer's describe step. Commits and pushes.";
  instructions = [ (role ./role.md) ];
}
