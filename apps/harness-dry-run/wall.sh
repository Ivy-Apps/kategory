# shellcheck shell=bash disable=SC2154 # config and eval_tools are set by harness-dry-run.sh and default.nix
# The wall around one eval turn. It hides the machine from a test agent: other
# trials, the home folder, the checkout, the rest of the store and earlier
# sessions' transcripts are not mounted, so an answer lying there cannot be
# read. It keeps answers out of reach. It is no security boundary: the login
# file and the network stay reachable from inside.

# in_wall <dir> <cwd> <closure file> <hidden file> <command>...
# Runs the command under bubblewrap in <cwd>, with the caller's environment and
# file descriptors, and returns its status. When the caller's shell dies, so
# does everything inside.
#   <dir>          the trial's folder, writable; <cwd> lies in it
#   <closure file> store paths to mount read-only, one a line, $eval_tools'
#                  closure among them: its bin is /bin and /usr/bin, and
#                  only a PATH with /bin finds it
#   <hidden file>  directories to show empty and read-only, one a line
# $config, the login folder, is writable, without what earlier sessions left.
# Returns 1 with one line on stderr, before the command starts, when there is
# no bubblewrap or no such directory to hide.
in_wall() {
  local dir=$1 cwd=$2 closure_file=$3 hidden_file=$4
  shift 4

  if ! command -v bwrap >/dev/null; then
    echo "harness-dry-run: an eval turn needs bubblewrap (bwrap), which runs on Linux only" >&2
    return 1
  fi
  local closure_paths hidden_paths path
  mapfile -t closure_paths <"$closure_file"
  mapfile -t hidden_paths <"$hidden_file"
  for path in "${hidden_paths[@]}"; do
    # bwrap mounts over an absent path without a word, and would hide nothing.
    if [[ ! -d $path ]]; then
      echo "harness-dry-run: no such directory to hide from an eval turn: $path" >&2
      return 1
    fi
  done

  local mounts=(--tmpfs /tmp --proc /proc --dev /dev)
  for path in "${closure_paths[@]}"; do mounts+=(--ro-bind "$path" "$path"); done
  mounts+=(--symlink "$eval_tools/bin" /bin --symlink "$eval_tools/bin" /usr/bin)
  # Names, TLS and the machine's own policy, each where the machine has it.
  for path in /etc/resolv.conf /etc/ssl/certs/ca-certificates.crt /etc/claude-code/managed-settings.json; do
    mounts+=(--ro-bind-try "$path" "$path")
  done
  # What a session leaves in the login folder. The masks stay writable, as the
  # client writes there, and end with the turn.
  # https://code.claude.com/docs/en/claude-directory.md lists the folder.
  mounts+=(--bind "$config" "$config")
  for path in projects file-history session-env sessions shell-snapshots plans debug rm-guard \
    backups tasks todos paste-cache; do
    mounts+=(--tmpfs "$config/$path")
  done
  mounts+=(--bind-data 4 "$config/history.jsonl" --bind "$dir" "$dir")
  # --remount-ro covers one mount, not those below it.
  for path in "${hidden_paths[@]}"; do mounts+=(--tmpfs "$path" --remount-ro "$path"); done
  mounts+=(--remount-ro /)

  # By descriptor: a closure is long, and ps would show it.
  bwrap --unshare-user --unshare-pid --die-with-parent --new-session \
    --args 3 --chdir "$cwd" -- "$@" \
    3< <(printf '%s\0' "${mounts[@]}") 4</dev/null
}
