# `ctx`: a branch diff written once to a cached folder, for every agent to read.
# Its logic is in ctx.py; test_ctx.py runs it on temp git repos. It runs the
# session's own git, the one the agent already works with.
{ pkgs }:

let
  # rule_match.py as a Python library: ctx lists Claude rules with it, and an
  # agent's hook adapter loads them with it (passthru.ruleMatch).
  ruleMatch = pkgs.python3Packages.toPythonModule (
    pkgs.runCommand "rule-match" { } ''
      site=$out/${pkgs.python3.sitePackages}
      install -Dm644 ${./rule_match.py} $site/rule_match.py
      # A hook pays for compiling on every tool call, and the store cannot hold
      # a cache written at run time. Unchecked: a store path never changes.
      ${pkgs.python3.interpreter} -m compileall -q --invalidation-mode unchecked-hash $site
    ''
  );
in
# flake8 off: `python-lint` and `python-types` are the Python gate.
(pkgs.writers.writePython3Bin "ctx" {
  doCheck = false;
  libraries = [ ruleMatch ];
} (builtins.readFile ./ctx.py)).overrideAttrs
  (old: {
    passthru = (old.passthru or { }) // {
      inherit ruleMatch;
    };
  })
