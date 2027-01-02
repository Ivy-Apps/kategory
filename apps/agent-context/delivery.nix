# checks.<client>-delivery: what one client really sends for every role, lead
# and skill, from its captured requests. Each text of ours arrives as often as
# it should, with the role's tools, and the client's own text equals its
# committed record. delivery.sh does the work.
#
# Three derivations, so that a red check still lets you print a request, and
# update the records while the check is red:
# - `prints`: each request whole, <flavor>/<name>.txt, for `just agent-context
#   <name>`. No finding fails it.
# - `record`: the client's own text, <flavor>.lock, which `just
#   probe-agents-hooks --update` commits. It fails while a text of ours is
#   wrong, so no record can accept that.
# - the check: the committed records against `record`.
{ pkgs, agent-context }:
{
  # Names the check: `claude`, `opencode` or `antigravity`.
  client,
  # `agents.manifest`'s value, over every flavor.
  manifest,
  # The backend's `delivery`: a directory of <flavor>/<name>.json, a directory
  # of <flavor>.lock, and where the client may differ from the manifest.
  captures,
  records,
  expected,
}:

let
  json = name: value: pkgs.writeText name (builtins.toJSON value);

  run =
    mode: args:
    pkgs.runCommand "${client}-delivery-${mode}" (
      args
      // {
        nativeBuildInputs = [ agent-context ];
        env = {
          inherit client;
          manifest = "${json "agent-context-manifest.json" manifest}";
          captures = "${captures}";
        }
        // args.env or { };
      }
    ) "bash ${./delivery.sh} ${mode}";

  prints = run "prints" { };

  record = run "record" {
    env.expected = "${json "${client}-delivery-expected.json" expected}";
  };
in
run "check" {
  env = {
    records = "${records}";
    built = "${record}";
  };
  passthru = { inherit prints record; };
}
