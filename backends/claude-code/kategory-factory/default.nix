# kategory-factory: serves the user's repositories, a chief and an admin from
# tabs of HERDR (ADR 0033). The program is the kernel's and knows no agent
# vendor. All it needs of Claude Code is here: the data file it reads, and the
# program it runs before it opens a tab (prepare.sh).
{
  pkgs,
  lib,
  claude-code,
  # claude-kategory: its server and its relay are what runs in the tabs.
  kategory,
  # The folder `kategory` keeps Claude Code's config in, relative to the home.
  configDir,
  # { chief, admin }: the instructions in each one's home, as files.
  homeTexts,
  # The kernel's program (kernel/app/mains/factory).
  factory,
}:

let
  shellCheck = import ../../../tools/shell-check { inherit pkgs; };

  # The rules are Claude Code's. Nobody is at the computer to answer a prompt,
  # and auto mode may hold back a command that ends other sessions.
  allowed = {
    chief = [ "Bash(kategory-factory status)" ];
    admin = [ "Bash(kategory-factory *)" ];
  };

  # What the factory owns in each home, in the home's own layout.
  homes = pkgs.linkFarm "kategory-factory-homes" (
    lib.concatMapAttrs (home: allow: {
      "${home}/CLAUDE.md" = pkgs.runCommand "${home}-CLAUDE.md" { } "cp ${homeTexts.${home}} $out";
      "${home}/.claude/settings.json" = pkgs.writeText "${home}-settings.json" (
        builtins.toJSON { permissions = { inherit allow; }; }
      );
    }) allowed
  );

  prepare = shellCheck.writeShellApplication {
    name = "kategory-factory-prepare";
    runtimeInputs = [
      pkgs.coreutils
      pkgs.findutils
      pkgs.jq
    ];
    text = lib.concatLines [
      (lib.toShellVars {
        claude_bin = "${claude-code}/bin/claude";
        config_dir = configDir;
        inherit homes;
      })
      (shellCheck.fragment ../link/replace.sh)
      (shellCheck.fragment ../relay/trust.sh)
      (shellCheck.fragment ../kategory/may-serve.sh)
      (shellCheck.fragment ./prepare.sh)
    ];
  };

  data = pkgs.writeText "kategory-factory.json" (
    builtins.toJSON {
      names = {
        # The second is what the wrapper of nixpkgs starts.
        agents = [
          "claude"
          ".claude-wrapped"
        ];
        serve = "remote-control";
        remoteFlag = "--remote-control";
        loop = kategory.serveLoop.name;
        relay = kategory.kategoryRelay.name;
      };
      inside = [
        (lib.getExe kategory.kategoryRelay)
        "inside"
      ];
      prepare = lib.getExe prepare;
      launcher = [ (lib.getExe kategory.remoteControl) ];
      # A home is no project: a worktree of it would lack the files above.
      homeFlags = [
        "--spawn"
        "same-dir"
      ];
      tmux = {
        program = lib.getExe pkgs.tmux;
        # ../chief/chief.sh and ../relay/relay.sh name their sockets so.
        prefixes = [
          "chief-"
          "claude-relay-"
        ];
        # The old factory's (../chief/admin.sh).
        except = [ "chief-admin" ];
      };
      seconds = {
        up = 60;
        steady = 5;
        end = 30;
      };
    }
  );
in
shellCheck.writeShellApplication {
  name = "kategory-factory";
  # A Mac without Apple's developer tools has a git that only asks for them.
  runtimeInputs = [ pkgs.git ];
  # For its check.
  passthru = { inherit data prepare; };
  # `update` looks for the entry of the user's Nix profile that holds "$0".
  text = ''exec ${factory} --data ${data} --self "$0" "$@"'';
}
