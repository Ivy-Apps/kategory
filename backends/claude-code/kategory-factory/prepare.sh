# shellcheck shell=bash disable=SC2154,SC2312 # set by default.nix, and the assembled script, checked whole, has the pipefail that keeps a pipe's failure
# What kategory-factory runs before it opens the folders it is given, possibly
# none. It writes the files the factory owns in chief's and admin's homes, so
# each start brings this version's. Everything else there is the user's, such
# as CLAUDE.local.md. Then it checks the login and trusts each folder, one
# after the other: servers that start side by side would lose each other's
# writes to Claude Code's file.

refuse() {
  printf 'kategory-factory: %s\n' "$@" >&2
  exit 1
}

export CLAUDE_CONFIG_DIR="$HOME/$config_dir"
mkdir -p "$CLAUDE_CONFIG_DIR"

for home in chief admin; do
  (cd "$homes/$home" && find -L . -type f) | while IFS= read -r file; do
    target="$HOME/.kategory-factory/$home/${file#./}"
    mkdir -p "${target%/*}"
    replace_file "$homes/$home/$file" "$target"
  done
done

[ "$#" = 0 ] || need_login
for folder in "$@"; do
  trust_folder "$folder"
done
