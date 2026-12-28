#!/usr/bin/env bash
# The line the spawn hook tells a lead to run "as written" must start the
# successor when the lead's shell stands outside the run's worktree. The
# repository's own relay.sh runs; `state`, tmux and sleep are stand-ins. The
# stand-in `state` finds the run in the run's worktree alone, as
# docs/bindings.md says. Needs runghc.
set -uo pipefail

work=$(mktemp -d) || exit 125
mkdir "$work/bin" "$work/run" "$work/launched" || exit 125

cat >"$work/Main.hs" <<HS || exit 125
import Data.Text.IO qualified as Text
import State.Hook (spawnHeld)
import State.Run (Principal (..), Run (..))

main :: IO ()
main = Text.putStrLn (spawnHeld (Just "claude-relay") (Run "r1" TheUser "engineer" "$work/run" 1))
HS
told=$(runghc --ghc-arg=-XOverloadedStrings -ikernel "$work/Main.hs") || exit 125
# shellcheck disable=SC2016 # the backticks are the text's own
line=$(sed -n 's/^fix: run `\(.*\)` in Bash, as written: .*/\1/p' <<<"$told")
[ -n "$line" ] || exit 125
echo "told: $line"

cat >"$work/bin/state" <<SH || exit 125
#!/usr/bin/env bash
if [ "\$PWD" != "$work/run" ]; then
  echo "state: no run at \$PWD" >&2
  exit 2
fi
echo "successor dir: $work/launched"
SH
printf '#!/usr/bin/env bash\n' | tee "$work/bin/tmux" >"$work/bin/sleep" || exit 125
printf '#!/usr/bin/env bash\nexec bash "%s/relay/relay.sh" "$@"\n' "$PWD" >"$work/bin/claude-relay" || exit 125
chmod +x "$work"/bin/* || exit 125

cd "$work/launched" || exit 125
PATH="$work/bin:$PATH" CLAUDE_PID=1 XDG_STATE_HOME="$work/log" bash -c "$line" || exit 1
