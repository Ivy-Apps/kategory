# `relocate`, a script that copies a config tree and points the ~/.claude paths
# its text names at the copy (relocate.sh). It and its suite are byte-identical
# copies of backends/opencode/relocate.{sh,bats}: a backend may not import
# another. OpenCode moves to this one later, and its copy goes.
./relocate.sh
