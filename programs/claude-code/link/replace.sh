# shellcheck shell=bash

# replace_file <source> <target>: <target> becomes a private copy of <source>,
# mode 600 whatever the source's mode: the store's is read-only. Written
# beside, then renamed over, so a reader sees the whole old file or the whole
# new one. Each failure is handled here: a dev shell's hook runs this without
# errexit. No GNU flag: on a Mac the wrapper finds the system's own mv. `-f`:
# mv would ask before replacing a read-only target.
replace_file() {
  local source=$1 target=$2 scratch
  # mktemp makes the file with mode 600.
  scratch=$(mktemp "${target%/*}/.${target##*/}.XXXXXX") || return
  if ! { cat "$source" >"$scratch" && mv -f "$scratch" "$target"; }; then
    rm -f "$scratch"
    return 1
  fi
}
