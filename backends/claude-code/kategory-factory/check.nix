# kategory-factory as it is built: the kernel's program reads the data file Nix
# wrote, and `prepare` keeps its word on chief's and admin's homes, the login
# and the trust. Claude Code runs for real only to say that nobody is logged in.
{ pkgs, kategoryFactory }:

pkgs.runCommand "kategory-factory-check"
  {
    nativeBuildInputs = [
      pkgs.jq
      pkgs.gitMinimal
    ];
  }
  ''
    fail() {
      echo "$1" >&2
      exit 1
    }
    export HOME=$PWD/home
    factory=$HOME/.kategory-factory
    mkdir -p "$factory/chief" "$factory/admin" "$HOME/.claude-kategory"

    # A data file it cannot read has another message.
    status=0
    env -i HOME="$HOME" ${pkgs.lib.getExe kategoryFactory} status 2>refusal || status=$?
    [ "$status" = 1 ] && grep -q "start HERDR first" refusal ||
      fail "outside HERDR it exits $status and says: $(cat refusal)"

    # Each program it names is there.
    jq -r '.prepare, .inside[0], .launcher[0], .tmux.program' ${kategoryFactory.data} |
      while IFS= read -r program; do [ -x "$program" ] || fail "no program $program"; done

    # With nothing to open it needs no login, and writes only what it owns.
    echo old >"$factory/admin/CLAUDE.md"
    echo mine >"$factory/admin/CLAUDE.local.md"
    ${pkgs.lib.getExe kategoryFactory.prepare}
    grep -q "The home of chief" "$factory/chief/CLAUDE.md" || fail "chief's home has not its text"
    grep -q "The home of admin" "$factory/admin/CLAUDE.md" || fail "an old file of admin's home stays"
    [ "$(cat "$factory/admin/CLAUDE.local.md")" = mine ] || fail "the user's own file changed"
    for home in chief admin; do
      head -1 "$factory/$home/CLAUDE.md" | grep -q "CLAUDE.local.md" || fail "$home's home says not where the user's text goes"
    done
    # The Skill tool refuses chief: it reads the file, whose folder nothing expands.
    grep -qF '~/.claude-kategory/skills/chief/SKILL.md' "$factory/chief/CLAUDE.md" &&
      grep -qF "\''${CLAUDE_SKILL_DIR}" "$factory/chief/CLAUDE.md" ||
      fail "chief's home says not where its skill is"
    jq -e '.permissions.allow == ["Bash(kategory-factory *)"]' "$factory/admin/.claude/settings.json" ||
      fail "admin may not run kategory-factory"
    find "$factory" -type f -exec cksum {} + | sort >once
    ${pkgs.lib.getExe kategoryFactory.prepare}
    find "$factory" -type f -exec cksum {} + | sort | diff once - || fail "a second run changes a home"

    # Logged out, no folder is trusted.
    status=0
    ${pkgs.lib.getExe kategoryFactory.prepare} "$factory/chief" 2>refusal || status=$?
    [ "$status" = 1 ] && grep -q "claude-kategory auth login" refusal ||
      fail "logged out it exits $status and says: $(cat refusal)"
    [ ! -e "$HOME/.claude-kategory/.claude.json" ] ||
      jq -e '.projects == null or .projects == {}' "$HOME/.claude-kategory/.claude.json" ||
      fail "it trusted a folder while logged out"

    # Logged in, by a stand-in for Claude Code, the folder is trusted.
    printf '%s\n' '#!${pkgs.runtimeShell}' "echo '{\"authMethod\": \"claude.ai\"}'" >claude
    chmod +x claude
    sed "s|^claude_bin=.*|claude_bin=$PWD/claude|" ${pkgs.lib.getExe kategoryFactory.prepare} >prepare
    ${pkgs.runtimeShell} prepare "$factory/chief" || fail "logged in it cannot trust a folder"
    jq -e --arg dir "$factory/chief" '.projects[$dir].hasTrustDialogAccepted' "$HOME/.claude-kategory/.claude.json"
    touch "$out"
  ''
