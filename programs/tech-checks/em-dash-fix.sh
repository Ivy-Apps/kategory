# shellcheck shell=bash
# Replaces each em-dash (U+2014) with `-` in the files given. Only files that
# hold one are rewritten, so the rest keep their bytes and mtime, as
# `treefmt --ci` needs. Binary files are skipped. The em-dash is spelled as
# bytes here so this script never rewrites itself.

main() {
  local em_dash=$'\xe2\x80\x94'
  local -a hits=()
  [ "$#" -gt 0 ] || return 0
  # shellcheck disable=SC2312 # the wait below reads grep's status
  mapfile -d '' hits < <(grep -lIZF -e "$em_dash" -- "$@")
  # grep exits 1 when no file matches: nothing to do. 2 is an error.
  wait "$!" || [ "$?" -eq 1 ]
  [ "${#hits[@]}" -gt 0 ] || return 0
  sed -i "s/$em_dash/-/g" -- "${hits[@]}"
}

main "$@"
