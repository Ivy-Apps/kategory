{ role }:
{
  description = "Answers one question alone from the files its prompt names, blind to anyone else's pick, or says UNSURE. Changes nothing.";
  instructions = [ (role ./role.md) ];
  effort = "medium";
  family = "researcher";
}
