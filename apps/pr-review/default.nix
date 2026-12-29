# The pr-review workflow's own tools. post.py is checked by the python tech
# checks, not packaged here.
{
  pkgs,
  # The kernel whose run store the loop reads: the review flavor's own.
  state,
}:

let
  shellCheck = import ../../tools/shell-check { inherit pkgs; };
in
{
  # `review-loop`: a pr-review run to its end in at most four fresh sessions.
  # See review-loop.sh.
  reviewLoop = shellCheck.writeShellApplication {
    name = "review-loop";
    runtimeInputs = [
      pkgs.jq
      state
    ];
    text = ''
      ${shellCheck.fragment ./review-loop.sh}
      review_loop "$@"
    '';
  };
}
