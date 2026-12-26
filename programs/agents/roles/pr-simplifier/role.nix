{ role }:
{
  description = "Checks from a fresh context that a PR body has its six blocks and that its open part tells how the change works (row S0), at the engineer's simplify step. Edits the body only.";
  instructions = [ (role ./role.md) ];
}
