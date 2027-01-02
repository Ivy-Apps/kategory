# shellcheck shell=bash disable=SC2154 # delivery.nix sets the inputs
# checks.<client>-delivery: what one client's captured requests hold, see
# delivery.nix. Reads $client, $manifest and $captures.
#
# - `prints`: writes each request whole, its parts marked with their owner, to
#   $out/<flavor>/<name>.txt. A fault in the request does not stop it.
# - `record`: writes the client's own text and tools to $out/<flavor>.lock, but
#   only once every text of ours arrives as $expected says.
# - `check`: compares $built, what `record` wrote, with the committed $records.
#
# Exit codes, as agent-context's: 1 a finding, 2 an error. Only a finding says
# what to do about it.
set -euo pipefail

# Sets `captured` to the capture files under $1. -L: a flavor may be a link.
find_captures() {
  local files
  files=$(find -L "$1" -name '*.json' | LC_ALL=C sort)
  mapfile -t captured <<<"$files"
}

say() { echo "$client-delivery: $*" >&2; }

case "$1" in
  prints)
    find_captures "$captures"
    for capture in "${captured[@]}"; do
      print=$out/${capture#"$captures/"}
      mkdir -p "${print%/*}"
      agent-context print "$manifest" "$capture" >"${print%.json}.txt"
    done
    ;;

  record)
    find_captures "$captures"
    code=0
    agent-context split "$manifest" "$expected" "${captured[@]}" >&2 || code=$?
    case $code in
      0) ;;
      1)
        say "the lines above are at fault in OUR text, tools or expected data."
        echo "Each starts with its flavor and name. Fix the text, or what hands it to" >&2
        echo "the client. No record can accept this. To see a request whole, run" >&2
        echo "\`nix build .#checks.<system>.$client-delivery.prints\`, then read" >&2
        echo "result/<flavor>/<name>.txt." >&2
        exit 1
        ;;
      *) exit "$code" ;;
    esac

    mkdir "$out"
    for flavor in "$captures"/*; do
      find_captures "$flavor"
      agent-context record "$manifest" "${captured[@]}" >"$out/${flavor##*/}.lock"
    done
    ;;

  check)
    code=0
    agent-context drift "$client-delivery" "$records" "$built" >&2 || code=$?
    case $code in
      0) ;;
      1)
        cat >&2 <<'EOF'
Our text arrived as built. A record moves when the client changed, or when this
branch changed one of these. The rows do not say which:
- a role, a skill or a tool grant
- the denied tools or auto mode rules in Claude Code's settings
- the description or schema of OpenCode's `spawn_agents` tool
- on Antigravity, a skill that gains a part
Equal requests are recorded once, under the first name that has them: a row
"moved to" that name is no change of text.
So before you update:
- A branch with neither a client bump nor such a change should not see this.
  Find out why.
- Else read the rows. Do our instructions still fit what the client sends?
  Then `just probe-agents-hooks --update` writes the records.
EOF
        exit 1
        ;;
      *) exit "$code" ;;
    esac
    find_captures "$captures"
    echo "$client-delivery: ${#captured[@]} requests PASS" | tee "$out"
    ;;

  *)
    echo "delivery.sh: unknown mode $1" >&2
    exit 2
    ;;
esac
