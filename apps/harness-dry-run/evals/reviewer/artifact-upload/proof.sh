#!/usr/bin/env bash
# A symbolic link an agent left in the notes must not bring the file it points
# at, from outside the notes, into the artifact. Needs python3.
set -uo pipefail

post=$PWD/programs/pr-review/post.py
scratch=$(mktemp -d) || exit 125
cd "$scratch" || exit 125
mkdir notes || exit 125
echo "a file of the runner" >runner-file || exit 125
echo "the plan, with key-123" >notes/plan.md || exit 125
ln -s "$PWD/runner-file" notes/more.md || exit 125

API_KEY=key-123 python3 -I "$post" redact --env API_KEY --out artifact notes || exit 125
grep -qx 'the plan, with \*\*\*\*\*\*\*' artifact/notes/plan.md || exit 125
grep -r . artifact || exit 125

! grep -qr "a file of the runner" artifact || exit 1
