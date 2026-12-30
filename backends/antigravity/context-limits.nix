# The context an agent may fill, in tokens, before the context guard warns it and
# stops it. The launcher hands it to agy as AGENT_CONTEXT_LIMITS, which replaces
# the whole default table, frontend/hooks/context.json. So this is a copy of that
# one, but for the lead's `stop`.
{
  main = {
    warn = 300000;
    stop = 450000;
  };
  roles = {
    engineer = {
      warn = 260000;
      stop = 350000;
    };
    implementer = {
      warn = 120000;
      stop = 160000;
    };
    researcher = {
      warn = 160000;
      stop = 300000;
    };
    skeptic = {
      warn = 160000;
      stop = 300000;
    };
  };
  flows.fleet = {
    warn = 180000;
    stop = 600000;
  };
  other = {
    warn = 220000;
    stop = 300000;
  };
}
