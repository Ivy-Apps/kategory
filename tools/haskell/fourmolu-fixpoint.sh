# shellcheck shell=bash
# fourmolu in place to a fixpoint, on the files given: fourmolu 0.19 is not
# idempotent at 80 columns, so one pass can leave a file its own check rejects.
# Exits non-zero when any fourmolu call failed (it names an unparsable file and
# leaves it as it was) or when a file still changes after two passes.
#
# Passes are driven by hashes, never by fourmolu's output, which interleaves
# files in a batch. A file a pass leaves unchanged is fourmolu's fixpoint, so
# pass 2 runs only on what pass 1 changed, and a check only on what pass 2
# changed: a formatted tree costs one pass. fourmolu itself writes only the
# files whose bytes change, so their mtime stays.
#
# fourmolu reads one config per call, the fourmolu.yaml found walking up from
# the first file's directory: a batch spanning two configs formats all of it by
# the first. One fourmolu.yaml covers every `.hs` in this repository.

main() {
  # Read and written by inplace_changed, through bash's dynamic scope.
  local status=0
  local -a changed=()
  inplace_changed "$@"
  inplace_changed "${changed[@]}"
  local file
  for file in "${changed[@]}"; do
    fourmolu -q --mode check -- "$file" || {
      echo "fourmolu-fixpoint: no fixpoint after 2 passes: $file" >&2
      status=1
    }
  done
  return "$status"
}

# fourmolu in place on the files given, keeping a failure in `status`. Sets
# `changed` to the files whose bytes it changed. No file: nothing, since
# fourmolu given none fails.
inplace_changed() {
  local -a files=("$@")
  changed=()
  [ "${#files[@]}" -gt 0 ] || return 0
  local -a before after
  local sums
  sums=$(sha256sum -- "${files[@]}")
  mapfile -t before <<<"$sums"
  fourmolu -q --mode inplace -- "${files[@]}" || status=$?
  sums=$(sha256sum -- "${files[@]}")
  mapfile -t after <<<"$sums"
  local i
  for i in "${!files[@]}"; do
    [ "${before[i]}" = "${after[i]}" ] || changed+=("${files[i]}")
  done
}

main "$@"
