# shellcheck shell=bash
# run-id: the id of the run in what `state init` printed, on stdin; nothing
# when it names none. A program the end-to-end scripts share.
sed -n '/^run /{s/^run \([^ ]*\).*/\1/p;q;}'
