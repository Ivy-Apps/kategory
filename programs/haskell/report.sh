# shellcheck shell=bash
# The report cap both script families of a Haskell package (programs/haskell)
# share: ghcid.sh's verdicts and cabal.sh's logged runners.

max_report_lines=200 # keeps a wide breakage from flooding an agent's context

# Prints stdin, cut at a length an agent's context can afford. $1 is the file
# holding all of it, which the cut names.
print_capped() {
  local -a report
  mapfile -t report
  [ "${#report[@]}" -eq 0 ] || printf '%s\n' "${report[@]:0:max_report_lines}"
  if [ "${#report[@]}" -gt "$max_report_lines" ]; then
    printf '[... %s more lines, see %s]\n' "$((${#report[@]} - max_report_lines))" "$1"
  fi
}
