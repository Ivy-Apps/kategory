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
        echo "the client. No record can accept this. See a request whole with" >&2
        echo "\`just agent-context <name>\`." >&2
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
    differs=false
    for record in "$built"/*.lock; do
      flavor=$(basename "$record" .lock)
      if [ ! -e "$records/$flavor.lock" ]; then
        say "$flavor is captured, but has no records/$flavor.lock."
        differs=true
        continue
      fi
      code=0
      agent-context diff "$records/$flavor.lock" "$record" >&2 || code=$?
      case $code in
        0) ;;
        1)
          say "the CLIENT's own text or tools changed in $flavor, as the report above says."
          differs=true
          ;;
        *) exit "$code" ;;
      esac
    done
    for record in "$records"/*; do
      if [ ! -e "$built/${record##*/}" ]; then
        say "records/${record##*/} is the record of no captured flavor."
        differs=true
      fi
    done
    if "$differs"; then
      echo "Our text arrived as built. Read each report: do our instructions still fit" >&2
      echo "the client? Then \`just probe-agents-hooks --update\` writes the records." >&2
      exit 1
    fi
    find_captures "$captures"
    echo "$client-delivery: ${#captured[@]} requests PASS" | tee "$out"
    ;;

  *)
    echo "delivery.sh: unknown mode $1" >&2
    exit 2
    ;;
esac
