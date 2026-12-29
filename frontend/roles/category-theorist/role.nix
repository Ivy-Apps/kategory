{ role }:
{
  description = "Draws one olog that answers one question about a subject, then checks and renders it with `olog`. Writes only its output dir.";
  instructions = [ (role ./role.md) ];
  effort = "medium";
}
