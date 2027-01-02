# claude-kategory: the factory's harness for anyone with Nix, in its own
# config dir. A pure half, the factory profile as Claude Code's files under
# ~/.claude-kategory in the store, and an effect half, the wrapper that links
# them in and starts Claude Code. Nothing of the user's ~/.claude or
# ~/.claude.json is read or written. `passthru.remoteControl` is
# claude-kategory-rc: the same, started as a Remote Control server.
{
  pkgs,
  lib,
  claude-code,
  # seconds -> codegen's mkTarget, its settings running the lead's sleeper
  # sleeping that long before its check.
  mkTarget,
  # How long the lead's sleeper sleeps: apps/harness-dry-run shortens it.
  wakeSleep,
  foldTargets,
  # A setup's agent files as rows, { path; source; holds; } (../default.nix).
  mkRows,
  # The folded factory profile and its settings, as claude-factory gets them.
  profile,
  settings,
  # The roles' agents/<name>.md rendered with `profile`, as `renderRoles` in
  # ../default.nix gives them.
  roles,
  # Permission deny rules that hold off the factory too: no push to main, no
  # reading credentials or keys.
  deny,
  # The gh on the harness's PATH, ahead of the caller's: apps/harness-dry-run
  # swaps in its fake.
  gh ? pkgs.gh,
  # flags -> claude-relay starting its sessions with them (../relay).
  mkRelay,
  # { flags, configDir } -> claude-kategory-relay starting its sessions with
  # them (../kategory-relay).
  mkKategoryRelay,
  # flags -> chief starting its sessions with them (../chief).
  mkChief,
  # The grep -E pattern a ~/.claude path hits: relocate.sh fails on one left.
  homePathPattern,
  # The OTLP export env in `settings`, and the program that starts `state
  # listener`, which receives it.
  telemetryEnv,
  listener,
  # event -> entry -> settings -> settings with the entry on that Claude event
  # (../codegen/hooks.nix).
  withEntry,
  # The file with what an agent is told when its user is on the phone.
  remoteText,
  # Off, neither: apps/harness-dry-run, whose sessions must not start a
  # listener that writes into its throwaway store and holds the port.
  telemetry ? true,
}:

let
  shellCheck = import ../../../tools/shell-check { inherit pkgs; };
  home = import ../codegen/home.nix { inherit lib; };

  name = "claude-kategory";
  configDir = ".${name}";

  # What the user may choose and Claude Code saves to their settings.json.
  # `--settings` outranks that file, so any of these left in would undo the
  # user's choice on every launch. Not enabledPlugins: Claude Code merges it
  # per plugin id, so the harness's plugins and the user's both load.
  userKeys = [
    "model"
    "effortLevel"
    "modelSettings"
    "theme"
  ];

  # Each rule naming the ~/.claude config dir, kept and repeated for this
  # one: the user's own ~/.claude login stays as guarded as the one here.
  denyHere = lib.map (lib.replaceStrings [ "~/.claude/" ] [ "~/${configDir}/" ]) (
    lib.filter (lib.hasInfix "~/.claude/") deny
  );

  # The factory leaves force pushes to GitHub's branch protection.
  # That choice is the factory's alone: this flavor keeps denying them.
  forcePushDeny = [
    "Bash(git push --force *)"
    "Bash(git push -f *)"
  ];

  # Files that hold a key, a token or a password, for a computer that is the
  # user's own. Not in ../deny.nix: the factory's managed settings read that.
  secretFileDeny = lib.map (path: "Read(~/${path})") [
    ".aws/**"
    ".azure/**"
    ".claude.json"
    "${configDir}/.claude.json"
    ".config/gcloud/**"
    ".config/gh/hosts.yml"
    ".config/sops/age/**"
    "Library/Application Support/sops/age/**"
    ".docker/config.json"
    ".git-credentials"
    ".gnupg/**"
    ".kube/config"
    ".local/share/keyrings/**"
    "Library/Keychains/**"
    ".netrc"
    ".npmrc"
    ".terraform.d/credentials.tfrc.json"
    ".vault-token"
  ];

  telemetrySettings =
    if telemetry then
      # No matcher: every start source. Its stdout would reach the model, so it
      # prints nothing. A start waits on its SessionStart hooks, so a hung
      # check gets 5 s.
      withEntry "SessionStart" {
        hooks = [
          {
            type = "command";
            command = listener;
            timeout = 5;
          }
        ];
      } settings
    else
      settings // { env = removeAttrs settings.env (lib.attrNames telemetryEnv); };

  # `remoteText` for a session under claude-kategory-rc and each of its
  # subagents, and for the sessions a relay or chief starts from it: the
  # variable carries over to them. Any other session gets nothing printed.
  # A resumed or forked session still holds it, a compacted one lost it.
  withRemoteText =
    let
      hook = event: {
        hooks = [
          {
            type = "command";
            command = ''[ -z "$CLAUDE_RELAY_REMOTE_CONTROL" ] || ${lib.getExe' pkgs.coreutils "cat"} ${remoteContext event}'';
          }
        ];
      };
      # JSON for both: SubagentStart gives the model no plain stdout.
      remoteContext =
        event:
        pkgs.runCommand "remote-${event}.json" { nativeBuildInputs = [ pkgs.jq ]; } ''
          jq -n --arg event ${event} --rawfile text ${remoteText} \
            '{hookSpecificOutput: {hookEventName: $event, additionalContext: $text}}' >$out
        '';
    in
    lib.flip lib.pipe [
      (withEntry "SessionStart" (hook "SessionStart" // { matcher = "startup|clear|compact"; }))
      (withEntry "SubagentStart" (hook "SubagentStart"))
    ];

  target = mkTarget wakeSleep {
    inherit name profile;
    settings = lib.recursiveUpdate (removeAttrs (withRemoteText telemetrySettings) userKeys) {
      permissions.deny = settings.permissions.deny ++ deny ++ forcePushDeny ++ secretFileDeny ++ denyHere;
      # The harness's own files: what link.sh writes in the config dir, and
      # the store its skills and roles link into and its instructions name.
      # Only these: the rest of the config dir holds secrets (.claude.json
      # keeps MCP env and headers in plain text) and transcripts, so reading
      # it keeps prompting. Claude Code allows a read through a symlink only
      # when both the link and its target match. Read only. `//` is an
      # absolute path: a single `/` would anchor at this settings file's own
      # store dir. `or [ ]` keeps an allow list added upstream:
      # recursiveUpdate replaces whole lists.
      permissions.allow =
        (settings.permissions.allow or [ ])
        ++ lib.map (path: "Read(~/${configDir}/${path})") [
          "skills/**"
          "agents/**"
          "CLAUDE.md"
        ]
        ++ [ "Read(/${builtins.storeDir}/**)" ];
    };
  };

  # A session another one starts, a successor's or chief's agent's, starts as
  # this wrapper starts one, its files already linked by the session before it.
  sessionFlags = [
    "--settings"
    "${target.settingsFile}"
  ];
  relay = mkRelay sessionFlags;
  kategoryRelay = mkKategoryRelay {
    flags = sessionFlags;
    inherit configDir;
  };
  chief = mkChief sessionFlags;

  # What load.sh puts ahead of the caller's PATH. claude-kategory-relay starts
  # the session that takes a run on after a context handover, in a HERDR tab
  # (relay-host.sh). tmux and claude-relay do it for the agents of a fleet run,
  # which chief starts, and when opted in with
  # `AGENT_RELAY=claude-relay claude-kategory`.
  runtimePath = lib.makeBinPath (
    target.runtime
    ++ [
      claude-code
      relay
      kategoryRelay
      chief
      pkgs.tmux
      gh
      pkgs.git
      pkgs.jq
      pkgs.ripgrep
      pkgs.coreutils
      pkgs.python3
    ]
  );

  rows = mkRows {
    inherit profile roles;
    inherit (target) instructions skillFarm;
  };

  # The files in the layout of codegen/home.nix, folded so one path with two
  # sources is an eval error, then relocated: every link resolved and every
  # ~/.claude path in their text pointed at ~/.claude-kategory. Not the
  # settings, whose deny rules name both dirs on purpose and go in as
  # `--settings` from the store.
  files = pkgs.runCommand "${name}-home" { } ''
    bash ${./relocate.sh} ${
      pkgs.linkFarm "${name}-links" (foldTargets (map (row: { ${row.path} = row.source; }) rows))
    } "$out" ${configDir} ${lib.escapeShellArg homePathPattern}
  '';

  # A program over these files that starts Claude Code, with `beforeStart`
  # spliced in once they are linked: the one list of what both programs share.
  mkWrapper =
    { beforeStart, ... }@args:
    shellCheck.writeShellApplication (
      removeAttrs args [ "beforeStart" ]
      // {
        text = lib.concatLines (
          [
            (lib.toShellVars {
              claude_bin = "${claude-code}/bin/claude";
              config_dir = configDir;
              store_dir = builtins.storeDir;
              skills_dir = "${files}/${home.skillsDir}";
              agents_dir = "${files}/${home.agentsDir}";
              instructions_file = "${files}/${home.instructions}";
              settings_file = target.settingsFile;
              runtime_path = runtimePath;
              secret_files = target.secretFiles;
            })
            (shellCheck.fragment ./permission-mode.sh)
            (shellCheck.fragment ./relay-host.sh)
            (shellCheck.fragment ../link/replace.sh)
            (shellCheck.fragment ./link.sh)
          ]
          ++ beforeStart
          ++ [ (shellCheck.fragment ../load/load.sh) ]
        );
      }
    );

  serveLoop = shellCheck.writeShellApplication {
    name = "${name}-rc-loop";
    text = shellCheck.fragment ./serve-loop.sh;
  };

  # claude-kategory-rc: a Remote Control server, for work from the phone.
  remoteControl = mkWrapper {
    name = "${name}-rc";
    runtimeInputs = [
      pkgs.coreutils
      kategoryRelay
      pkgs.git
      pkgs.jq
    ];
    beforeStart = [
      (lib.toShellVars {
        # Holds an idle computer awake while the loop runs, and passes its
        # terminal and exit code on.
        keep_awake =
          if pkgs.stdenv.isDarwin then
            # -s holds on AC power only.
            [
              "/usr/bin/caffeinate"
              "-i"
              "-s"
            ]
          else
            # The host's own, as it talks to the host's systemd. By default it
            # would hold off a shutdown too.
            [
              "systemd-inhibit"
              "--what=idle:sleep"
              "--why=Agents you started from your phone"
            ];
        # systemd knows it since v257.
        no_prompt = lib.optional pkgs.stdenv.isLinux "--no-ask-password";
        # Its first argument is the seconds between a stop and the next start.
        serve_loop = [
          (lib.getExe serveLoop)
          "30"
        ];
        # For the functions of session.sh that start and end sessions, which
        # nothing here calls.
        claude = [ ];
        end_seconds = 0;
      })
      (shellCheck.fragment ../relay/trust.sh)
      (shellCheck.fragment ../relay/session.sh)
      (shellCheck.fragment ./may-serve.sh)
      (shellCheck.fragment ./remote-control.sh)
    ];
  };
in
mkWrapper {
  inherit name;
  passthru = {
    # The flake's packages.claude-kategory-rc.
    inherit remoteControl;
    # For the check that both credential deny rules and the read-only allow
    # rules reach `--settings`.
    inherit (target) settingsFile;
    # For the check that a swapped-in gh is the one hooks and the kernel find.
    inherit runtimePath;
    # For the checks that run the built relay, and ../kategory-factory.
    inherit kategoryRelay serveLoop;
    # For `flavors` (../default.nix): the config dir as the files' text spells
    # it, and each relocated file with what it holds.
    configDir = "~/${configDir}";
    rows = map (row: {
      file = "${files}/${row.path}";
      inherit (row) holds;
    }) rows;
  };
  runtimeInputs = [ pkgs.coreutils ];
  beforeStart = [ ];
}
