# claude-kategory builds, so its relocated files name no ~/.claude path
# (relocate.sh) and its wrapper passes shellcheck, and its `--settings` denies
# reading the login in both ~/.claude and ~/.claude-kategory, the picker
# every flavor denies, force pushes and pushes to main, and allows reading the
# harness files Nix writes in ~/.claude-kategory and the store without a
# prompt, in exactly the rendered form Claude Code matches: a malformed pattern
# silently approves nothing. The rest of ~/.claude-kategory holds secrets and
# transcripts, so no rule opens the whole dir. The wrapper names a
# relay only by relay-host.sh's rule for a tab of either HERDR app, and has that
# relay on its PATH. chief is there too, and claude-relay, for the agents chief
# starts and the opt-in `AGENT_RELAY=claude-relay claude-kategory`.
#
# It runs the built claude-kategory-relay too: the kernel's program accepts the
# data file Nix wrote and gets claude-kategory's config dir with the caller's
# PATH as it was. Every name the factory's relay clears by name is one it
# drops, and its trust program refuses a folder the user never trusted.
#
# The relay's --remote-control rule reads the variable claude-kategory-rc marks
# its sessions with (remote-control.bats) and never drops it, and the built
# claude-kategory-rc refuses to start outside HERDR.
#
# The text for a user on the phone reaches a session and a subagent only under
# the variable claude-kategory-rc sets, in the form Claude Code takes.
#
# It also pins the context cuts and telemetry env it shares with
# claude-factory (../context-cuts.jq), its own SessionStart hook that starts
# the listener the telemetry goes to, and that a plugin the harness's settings enable
# reaches `--settings`: Claude Code merges enabledPlugins per plugin id, so
# the user's own plugins stay.
{
  pkgs,
  claude-kategory,
  remoteText,
}:

let
  withPlugin = claude-kategory.override (old: {
    settings = old.settings // {
      enabledPlugins."kategory-check@probe" = true;
    };
  });

  inherit (pkgs.lib) getExe;
  relay = claude-kategory.kategoryRelay;
  rc = claude-kategory.remoteControl;

  # The wrapper over a stand-in for the program, which prints what it got.
  relayEnvironment = relay.override {
    relay = pkgs.writeShellScript "relay-environment" ''
      printf '%s\n' "$CLAUDE_CONFIG_DIR" "$PATH"
    '';
  };
in
pkgs.runCommand "kategory-check" { nativeBuildInputs = [ pkgs.jq ]; } ''
  fail() {
    echo "$1" >&2
    exit 1
  }

  wrapper=${getExe claude-kategory}
  [ "$(grep -c 'AGENT_RELAY=' "$wrapper")" = 1 ] ||
    fail "claude-kategory sets AGENT_RELAY outside relay-host.sh's rule"
  grep -qx '  export AGENT_RELAY=claude-kategory-relay' "$wrapper" ||
    fail "claude-kategory does not name claude-kategory-relay"
  PATH=${claude-kategory.runtimePath} command -v claude-kategory-relay
  PATH=${claude-kategory.runtimePath} command -v claude-relay
  PATH=${claude-kategory.runtimePath} command -v chief

  export HOME=$PWD/home
  mkdir -p "$HOME/.claude-kategory"

  # 1 is outside HERDR, 2 a data file the program cannot read.
  status=0
  env -i HOME="$HOME" ${getExe relay} inside || status=$?
  [ "$status" = 1 ] || fail "claude-kategory-relay inside exits $status, not 1, outside HERDR"

  printf '%s\n' "$HOME/.claude-kategory" /callers/own/bin >expected
  env -i HOME="$HOME" PATH=/callers/own/bin ${getExe relayEnvironment} >got
  diff expected got || fail "claude-kategory-relay starts its program in another environment"

  # With no CLAUDE_CODE_* set, session_env clears only what it spells out.
  env -i ${pkgs.runtimeShell} -euo pipefail -c '
    source ${../relay/session.sh}
    cleared=()
    session_env
    printf "%s\n" "''${cleared[@]}"
  ' >cleared
  grep -vx -e -u cleared >factory-drops || fail "session_env clears no variable by name"
  jq -e --rawfile names factory-drops \
    '($names | split("\n") | map(select(. != ""))) - .drop == []' ${relay.data} ||
    fail "claude-kategory-relay passes on a name the factory's relay clears"

  jq -e '(.flags[] | select(.flag == "--remote-control") | .when)
      == ["CLAUDE_CODE_BRIDGE_SESSION_ID", "CLAUDE_RELAY_REMOTE_CONTROL"]
    and (.drop | index("CLAUDE_RELAY_REMOTE_CONTROL")) == null' ${relay.data} ||
    fail "claude-kategory-relay does not keep the next session under Remote Control"
  # The hooks print the remote text by the first, an agent waits out a limit by
  # the second: a relay's and chief's sessions keep both.
  for kept in CLAUDE_RELAY_REMOTE_CONTROL CLAUDE_CODE_RETRY_WATCHDOG; do
    jq -e --arg name "$kept" '.drop | index($name) == null' ${relay.data} ||
      fail "claude-kategory-relay drops $kept"
    env -i "$kept=1" ${pkgs.runtimeShell} -euo pipefail -c '
      source ${../relay/session.sh}
      cleared=()
      session_env
      printf "%s\n" "''${cleared[@]}"
    ' >cleared
    if grep -qx "$kept" cleared; then fail "session_env clears $kept"; fi
  done

  # remote_hook <event>: what claude-kategory's own hook on <event> prints.
  remote_hook() {
    jq -r --arg event "$1" '.hooks[$event][].hooks[].command
      | select(contains("CLAUDE_RELAY_REMOTE_CONTROL"))' ${claude-kategory.settingsFile} >hook
    [ "$(wc -l <hook)" = 1 ] || fail "$1 has not one hook for the remote text"
    ${pkgs.runtimeShell} hook || fail "the $1 hook failed"
  }
  # Claude Code cuts an additionalContext over 10,000 characters.
  for event in SessionStart SubagentStart; do
    # Not in $(...), which would drop a failure of the hook.
    remote_hook "$event" >printed
    [ ! -s printed ] || fail "a plain session's $event gets text"
    CLAUDE_RELAY_REMOTE_CONTROL=1 remote_hook "$event" >printed
    jq -e --arg event "$event" --rawfile text ${remoteText} '
      . == {hookSpecificOutput: {hookEventName: $event, additionalContext: $text}}
        and ($text | length > 0 and length <= 10000)' printed ||
      fail "under Remote Control $event gets: $(cat printed)"
  done

  status=0
  env -i HOME="$HOME" ${getExe rc} 2>refusal || status=$?
  [ "$status" = 1 ] || fail "claude-kategory-rc exits $status, not 1, outside HERDR"
  grep -q "start HERDR first" refusal || fail "claude-kategory-rc outside HERDR says: $(cat refusal)"

  # trust_of <dir>: the exit code of the data file's trust program.
  trust=$(jq -r .trust ${relay.data})
  trust_of() {
    local code=0
    CLAUDE_CONFIG_DIR=$HOME/.claude-kategory "$trust" "$1" "resume" || code=$?
    echo "$code"
  }
  mkdir trusted untrusted
  jq -n --arg dir "$PWD/trusted" '.projects[$dir].hasTrustDialogAccepted = true' \
    >"$HOME/.claude-kategory/.claude.json"
  [ "$(trust_of "$PWD/trusted")" = 0 ] || fail "the relay refuses a folder the user trusted"
  [ "$(trust_of "$PWD/untrusted")" = 2 ] || fail "the relay takes a folder nobody trusted"

  jq -e '.permissions.deny
    | index("Read(~/.claude/.credentials.json)")
      and index("Read(~/.claude-kategory/.credentials.json)")
      and index("AskUserQuestion")' \
    ${claude-kategory.settingsFile}
  jq -e '.permissions.deny
    | index("Bash(git push --force *)")
      and index("Bash(git push -f *)")
      and index("Bash(git push * main)")
      and index("Bash(git push * main:**)")
      and index("Bash(git push * *:main)")' \
    ${claude-kategory.settingsFile}
  jq -e --argjson factory ${pkgs.lib.escapeShellArg (builtins.toJSON (import ../deny.nix))} '
    ["Read(~/.netrc)", "Read(~/.gnupg/**)", "Read(~/.claude-kategory/.claude.json)"] as $here
    | ($here - .permissions.deny == []) and ($here - $factory == $here)
      and all(.permissions.deny[]; contains("gh auth token") | not)' \
    ${claude-kategory.settingsFile}
  jq -e '.permissions.allow
    | index("Read(~/.claude-kategory/skills/**)")
      and index("Read(~/.claude-kategory/agents/**)")
      and index("Read(~/.claude-kategory/CLAUDE.md)")
      and index("Read(//nix/store/**)")
      and index("Read(~/.claude-kategory/**)") == null' \
    ${claude-kategory.settingsFile}
  jq -f ${../context-cuts.jq} ${claude-kategory.settingsFile}
  jq -e '[.hooks.SessionStart[].hooks[] | select(.command | endswith("/bin/state-listener-start"))]
    | length == 1' ${claude-kategory.settingsFile} ||
    { echo "claude-kategory does not start the listener on SessionStart" >&2; exit 1; }
  jq -e '.enabledPlugins["kategory-check@probe"] == true' ${withPlugin.settingsFile} ||
    { echo "claude-kategory drops the harness's enabledPlugins" >&2; exit 1; }
  touch "$out"
''
