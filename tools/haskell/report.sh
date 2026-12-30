# shellcheck shell=bash
# The report cap both script families of a Haskell package (tools/haskell)
# share: ghcid.sh's verdicts and cabal.sh's logged runners.

max_report_lines=200 # keeps a wide breakage from flooding an agent's context

# Prints stdin, cut at a length an agent's context can afford: mostly its head,
# and its last lines, where a suite prints its total. $1 is the file holding all
# of it, which the cut names.
print_capped() {
  local -a report
  local cut tail=$((max_report_lines / 20))
  mapfile -t report
  cut=$((${#report[@]} - max_report_lines))
  if [ "$cut" -gt 0 ]; then
    printf '%s\n' "${report[@]:0:max_report_lines-tail}" \
      "[... $cut more lines, see $1]" "${report[@]:${#report[@]}-tail}"
  elif [ "${#report[@]}" -gt 0 ]; then
    printf '%s\n' "${report[@]}"
  fi
}
