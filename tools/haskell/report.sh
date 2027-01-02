# shellcheck shell=bash disable=SC2154 # Nix sets the package values first
# What both script families of a Haskell package (tools/haskell) share, ghcid.sh's
# session and cabal.sh's runners: the report cap, the package's source files and
# the refusal of one its cabal file does not list. Nix sets source_dirs before it.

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

# Exits 2 naming each source file whose module the cabal file $1 does not list.
# Neither GHCi nor cabal loads one, so a failing spec in it would read as green.
# Any word of the cabal file outside its comments counts as listed.
# In Bash, not Haskell: it is a word lookup needed before anything is built, so a
# Haskell program would be much more to carry.
refuse_unlisted() {
  local -A listed=()
  local -a line_words files unlisted=()
  local word file module
  while IFS=$', \t' read -r -a line_words || [ "${#line_words[@]}" -gt 0 ]; do
    [[ "${line_words[0]-}" != --* ]] || continue
    for word in "${line_words[@]}"; do
      # A `main-is` names its file.
      word=${word%.hs}
      [ -z "$word" ] || listed[$word]=1
    done
  done <"$1"
  hs_files files
  for file in "${files[@]}"; do
    module_of "$file"
    # A file named just `.hs` has no module, and Bash takes no empty key.
    if [ -z "$module" ] || [ -z "${listed[$module]-}" ]; then
      unlisted+=("$file")
    fi
  done
  [ "${#unlisted[@]}" -gt 0 ] || return 0
  printf '%s\n' "$1 does not list these, so nothing checks them. A new module needs" \
    'registering there; a scratch file needs deleting.' "${unlisted[@]}" >&2
  exit 2
}

# Sets the caller's module to the one the source file $1 holds: its path from the
# first capitalized folder, as those above it are the package's, or its bare name
# with none. No output to capture: a fork per file is slow over a whole package.
module_of() {
  module=${1##*/}
  [[ ! "$1" =~ (^|/)([[:upper:]].*)$ ]] || module=${BASH_REMATCH[2]}
  module=${module%.hs}
  module=${module//\//.}
}

# Sets the array named $1 to every `.hs` under source_dirs, hidden ones too, as
# fourmolu's own walk of a directory finds them.
hs_files() {
  local -n into=$1
  local dir
  into=()
  shopt -s globstar nullglob dotglob
  for dir in "${source_dirs[@]}"; do
    into+=("$dir"/**/*.hs)
  done
  shopt -u globstar nullglob dotglob
}
