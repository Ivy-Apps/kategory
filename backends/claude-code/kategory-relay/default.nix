# claude-kategory-relay: opens the session that takes a run on after a context
# handover in a new HERDR tab, then ends the old one. The program is the
# kernel's and knows no agent vendor. All it needs of Claude Code is here: the
# data file it reads, and the program that asks for a folder's trust. A
# session finds the wrapper by name through AGENT_RELAY
# (../kategory/relay-host.sh).
{
  pkgs,
  lib,
  # The next session's command line before its own flags: Claude Code and the
  # flags its flavor starts with.
  claude,
  # The flavor's config dir, relative to the home.
  configDir,
  # The kernel's program (kernel/app/mains/relay).
  relay,
}:

let
  shellCheck = import ../../../tools/shell-check { inherit pkgs; };

  # The kernel refuses limits that could outlast the call that runs it
  # (Processes.Relay.Data.Derived.Limits).
  seconds = {
    # The new tab gets to take the ticket.
    open = 20;
    # HERDR gets to answer one request.
    answer = 5;
    # The old session's turn gets to end before the first signal.
    idle = 30;
    # The old session gets to exit on each signal.
    end = 60;
    # One wait for the next session to bind the run, repeated until it does.
    poll = 5;
  };

  # <dir> <what to do once the user trusted it>: exit 0 when Claude Code
  # trusts <dir>, else the reason and the fix on stderr. Its own PATH never
  # reaches the relay's.
  trust = shellCheck.writeShellApplication {
    name = "claude-kategory-trust";
    runtimeInputs = [
      pkgs.jq
      pkgs.git
      pkgs.coreutils
      pkgs.gnused
    ];
    text = lib.concatLines [
      # For the functions of session.sh that start and end sessions, which
      # nothing here calls.
      (lib.toShellVars {
        inherit claude;
        end_seconds = seconds.end;
      })
      (shellCheck.fragment ../relay/trust.sh)
      (shellCheck.fragment ../relay/session.sh)
      ''trust_or_refuse "$@"''
    ];
  };

  data = pkgs.writeText "claude-kategory-relay.json" (
    builtins.toJSON {
      command = claude;
      login = [
        "auth"
        "status"
      ];
      pidVariable = "CLAUDE_PID";
      # What Claude Code sets in its Bash tool to name the calling session: the
      # next one must not start with it. By name, not by the CLAUDE_CODE_
      # prefix as ../relay/session.sh does: a user's provider and privacy
      # settings share that prefix and must carry over.
      # No document lists them all, so this is what Claude Code 2.1.357 sets,
      # the version flake.lock pins, and a newer one can set more. On a bump,
      # run `compgen -e | sort` in the Bash tool of an interactive session of
      # the new version. A name that is not in your own shell, in the harness's
      # `--settings` env or here is new: add it if it names the session.
      drop = [
        "AI_AGENT"
        "CLAUDECODE"
        "CLAUDE_CODE_BRIDGE_SESSION_ID"
        "CLAUDE_CODE_CHILD_NOTES_DIR"
        "CLAUDE_CODE_CHILD_SESSION"
        "CLAUDE_CODE_ENTRYPOINT"
        "CLAUDE_CODE_EXECPATH"
        "CLAUDE_CODE_MESSAGING_SOCKET"
        "CLAUDE_CODE_MESSAGING_TOKEN"
        "CLAUDE_CODE_PERSONS_COREDUMP_FILTER"
        "CLAUDE_CODE_REMOTE"
        "CLAUDE_CODE_REMOTE_SESSION_ID"
        "CLAUDE_CODE_SESSION_ATTENDED"
        "CLAUDE_CODE_SESSION_ID"
        "CLAUDE_CODE_STARTER_READS_FOLDER_SETTINGS"
        "CLAUDE_EFFORT"
        "CLAUDE_JOB_DIR"
        "CLAUDE_PID"
        "SESSION_INGRESS_URL"
        "STATE_SESSION"
      ];
      # Read before the drop. `variable` is the value of the one in `when`.
      flags = [
        {
          when = "always";
          flag = "--name";
          value = "session-name";
        }
        # ../kategory/permission-mode.sh exports it.
        {
          when = [ "CLAUDE_RELAY_PERMISSION_MODE" ];
          flag = "--permission-mode";
          value = "variable";
        }
        # Set in a session under Remote Control: the next one is too. The
        # second is ../kategory/remote-control.sh's own, as Claude Code unsets
        # its bridge id while offline. It is not in `drop`: every later
        # session needs it.
        {
          when = [
            "CLAUDE_CODE_BRIDGE_SESSION_ID"
            "CLAUDE_RELAY_REMOTE_CONTROL"
          ];
          flag = "--remote-control";
          value = "session-name";
        }
      ];
      trust = lib.getExe trust;
      inherit seconds;
    }
  );
in
shellCheck.writeShellApplication {
  name = "claude-kategory-relay";
  # For the checks of what it holds (../kategory/check.nix).
  passthru = { inherit data; };
  # No runtimeInputs: the next session inherits this PATH, which would grow at
  # each relay. The config dir is exported as ../kategory/link.sh does, since
  # Claude Code hides it from the Bash tool under
  # CLAUDE_CODE_SUBPROCESS_ENV_SCRUB. Without it the login check, the trust and
  # the next session would all use the user's own ~/.claude.
  text = ''
    export CLAUDE_CONFIG_DIR="$HOME"/${lib.escapeShellArg configDir}
    exec ${relay} --data ${data} "$@"
  '';
}
