# shellcheck shell=bash
# Replaces each em-dash (U+2014) with `-` in the files given. Only files that
# hold one are rewritten, so the rest keep their bytes and mtime, as
# `treefmt --ci` needs. Binary files are skipped. The em-dash is spelled as
# bytes here so this script never rewrites itself.

# Runs a pipeline's last command in this shell, so mapfile below fills main's
# `hits` and grep stays in the foreground, its status read through pipefail.
shopt -s lastpipe

main() {
  local em_dash=$'\xe2\x80\x94'
  local -a hits=()
  local status=0
  [ "$#" -gt 0 ] || return 0
  # shellcheck disable=SC2312 # pipefail, set by writeShellApplication, keeps grep's status
  grep -lIZF -e "$em_dash" -- "$@" | mapfile -d '' hits || status=$?
  # grep exits 1 when no file matches: nothing to do. 2 is an error, and ends
  # the script before any file is rewritten.
  [ "$status" -le 1 ] || exit "$status"
  [ "${#hits[@]}" -gt 0 ] || return 0
  sed -i "s/$em_dash/-/g" -- "${hits[@]}"
}

main "$@"
