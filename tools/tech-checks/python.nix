# Every .py in the repository against the root pyproject.toml.
{
  pkgs,
  claude,
  opencode,
  antigravity ? null,
  guards,
  state,
  fakeGh,
  # The repository checked, from its flake.nix (`./.`). A path literal, not
  # the flake's `self`: fileset refuses a store path string.
  root,
  # Files the repository's own tests read besides the ones named below.
  extraFiles ? [ ],
}:
let
  inherit (pkgs) lib;

  mutation = import ../mutation { inherit pkgs; };
  tools = import ./tools.nix { inherit pkgs; };

  pythonSource = lib.fileset.toSource {
    inherit root;
    fileset = lib.fileset.unions (
      [
        (root + "/pyproject.toml")
        # test_mutation_diff.py checks every path it names exists.
        (root + "/mutation-targets.toml")
        # By name, not by path: a path into another folder breaks Deslop's
        # a-tool-uses-only-tools. test_statusline.py holds the statusline to what
        # the old scripts printed.
        (lib.fileset.fileFilter (
          file:
          file.hasExt "py"
          || builtins.elem file.name [
            "statusline-corpus.json"
            # test_agent_hook.py holds the enums to the vocabulary Nix reads.
            "vocabulary.json"
            # test_agy_hook.py puts the translator's answers through it.
            "hook-wrapper.sh"
            # test_guards.py shapes Claude's payloads as the contract recorded them.
            "snapshot.json"
            # test_live.py checks one recorded live probe run.
            "live-run.json"
            # test_review_report_schema.py validates the kernel's golden
            # reports and checks the schema's enums against the kernel's names.
            "review-report.v3.schema.json"
            "review-report.v3.json"
            "review-report.v3.in-progress.json"
            "review-report.v3.run.json"
            "sarif-enums.json"
            # test_gaps_report_schema.py validates the kernel's golden gaps report
            # and checks the schema's enums against the kernel's names.
            "gaps-report.v1.schema.json"
            "gaps-report.json"
            "gap-enums.json"
            # test_claude_sessions.py holds the program to the answers the
            # kernel's SessionsSpec reads.
            "sessions-alive.json"
            "sessions-live.json"
            # test_post.py redacts a store on the kernel's own schema.
            "schema-open.sql"
          ]
        ) root)
      ]
      ++ extraFiles
    );
  };
in
{
  # The format half repeats `just format --ci`, so a miss shows in this job too.
  python-lint =
    pkgs.runCommand "python-lint"
      {
        nativeBuildInputs = [ tools.ruff ];
      }
      ''
        cd ${pythonSource}
        ruff check --no-cache .
        ruff format --no-cache --check .
        touch "$out"
      '';

  python-types =
    pkgs.runCommand "python-types"
      {
        nativeBuildInputs = [ tools.basedpyright ];
      }
      ''
        cd ${pythonSource}
        HOME=$TMPDIR basedpyright --pythonpath ${lib.getExe tools.python}
        touch "$out"
      '';

  python-tests = pkgs.runCommand "python-tests" (
    mutation.testEnv state
    // {
      nativeBuildInputs = [
        pkgs.git
        # hook-wrapper.sh reads an answer with it.
        pkgs.jq
        tools.python
      ];
      READ_GUARD = lib.getExe guards.read;
      WAIT_GUARD = lib.getExe guards.wait;
      SECRET_GUARD = lib.getExe guards.secret;
      CONTEXT_GUARD = lib.getExe guards.context;
      READ_GUARD_SOURCE = guards.sources.read;
      WAIT_GUARD_SOURCE = guards.sources.wait;
      AGENT_HOOK_CLAUDE = lib.getExe claude.hookAdapter.bin;
      # Each flavor's settings.json by name, as installed: test_guards.py runs
      # the hook commands they hold, as Claude Code does.
      CLAUDE_SETTINGS = builtins.toJSON (
        lib.listToAttrs (
          map (flavor: lib.nameValuePair flavor.name "${flavor.settingsFile}") (
            claude.packages ++ [ claude.factory.wrapper ]
          )
        )
      );
      AGENT_HOOK_CLAUDE_TOOLS = claude.hookAdapter.toolsFile;
      CLAUDE_SESSIONS = lib.getExe claude.sessions;
      AGENT_HOOK_OPENCODE = lib.getExe opencode.hookAdapter.bin;
      AGENT_HOOK_OPENCODE_TOOLS = opencode.hookAdapter.toolsFile;
      # The opencode-kategory profile's hooks: test_guards.py runs the
      # real kernel and guards through them.
      AGENT_HOOK_OPENCODE_MANIFEST = opencode.hookAdapter.manifest;
      STATUSLINE = lib.getExe claude.statusline;
      # test_post.py's review run reads its PR from it; gh.sh needs jq,
      # which only the package brings.
      FAKE_GH = lib.getExe fakeGh;
      PYTHON_SOURCE = pythonSource;
    }
    // lib.optionalAttrs (antigravity != null) {
      AGENT_HOOK_ANTIGRAVITY = lib.getExe antigravity.hookAdapter.bin;
      AGENT_HOOK_ANTIGRAVITY_TOOLS = antigravity.hookAdapter.toolsFile;
      # The antigravity-kategory profile's hooks and this backend's guards.
      AGENT_HOOK_ANTIGRAVITY_MANIFEST = antigravity.hookAdapter.manifest;
    }
  ) (builtins.readFile ./python-tests.sh);
}
