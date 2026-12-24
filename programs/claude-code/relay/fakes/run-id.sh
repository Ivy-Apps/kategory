# shellcheck shell=bash
# run-id: the id of the run in what `state init` printed, on stdin; nothing
# when it names none. Shared by the e2e.sh of the relay and of chief.
sed -n '/^run /{s/^run \([^ ]*\).*/\1/p;q;}'
