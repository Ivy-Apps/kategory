set shell := ["bash", "-euo", "pipefail", "-c"]

# Show available recipes
default:
    @just --list

# Lint all Nix files
lint:
    statix check -o errfmt .
    deadnix --fail .

# The rules live in deslop/rules/, the kernel's in kernel/deslop/rules/.
# `deslop explore .` draws the graph into deslop/diagram/index.html.
# `rules-check` holds the rules to their word: each pattern names a module, and
# each rule goes red on its planted fault in faults.yaml.
# See docs/adr/0008-deslop-enforces-the-architecture.md.
#
# Check the module graph against the architecture rules
architecture: (_quiet ".") (_quiet "kernel") && _prelude-io-fault
    rules-check alive .
    rules-check alive kernel
    rules-check faults .
    rules-check faults kernel

# `deslop check DIR`, and red where Deslop exits 0 all the same: on a WARNING,
# such as no rules loaded, and on a break its baseline accepts. The root's may
# accept a path Deslop cannot resolve, the kernel has none. Colour codes come
# before WARNING, so it is matched anywhere.
# `quoted`: a path, an import or a baseline entry is pull request text, so no
# line of it may read as a GitHub workflow command. The runner takes `::command::`
# at a line's start, past blanks and after a carriage return too, and `##[command]`
# anywhere in a line.
[private]
_quiet dir:
    #!/usr/bin/env bash
    set -euo pipefail
    dir={{ quote(dir) }}
    quoted='s/\r/\\r/g; s/##\[/##\\[/g; s/^/| /'
    out=$(deslop check "$dir" 2>&1 | sed "$quoted") || { printf '%s\n' "$out" >&2; exit 1; }
    printf '%s\n' "$out"
    [[ $out == *Checked* && $out != *WARNING* ]] || {
      echo "ERROR: deslop check $dir must check the modules and warn of nothing." >&2
      exit 1
    }
    if [[ $dir == kernel ]]; then
      [[ ! -e kernel/deslop/baseline.yaml ]] || {
        echo "ERROR: kernel/deslop/baseline.yaml must not exist: fix the break, do not accept it." >&2
        exit 1
      }
      exit 0
    fi
    accepted=$(yq '.[] | select(contains("#unresolved#") | not)' deslop/baseline.yaml 2>&1 | sed "$quoted") || { printf '%s\n' "$accepted" >&2; exit 1; }
    [[ -z $accepted ]] || {
      printf 'ERROR: deslop/baseline.yaml may accept only a path Deslop cannot resolve. Fix these:\n%s\n' "$accepted" >&2
      exit 1
    }

# hlint never says that a rule matches nothing, so this plants a break of the
# one on Prelude's IO: refused in a pure module, the app's too, and allowed in
# the app's e2e helpers.
[private]
_prelude-io-fault:
    #!/usr/bin/env bash
    set -euo pipefail
    hints() { printf 'module %s (shout) where\n\nshout :: IO ()\nshout = putStrLn "x"\n' "$1" | hlint --hint=.hlint.yaml - || true; }
    e2e=$(hints App.E2E.Planted)
    app=$(hints App.Planted)
    pure=$(hints Facts.Gaps.Logic.Planted)
    refused="Do IO in an effect's Impl"
    [[ $e2e == "No hints" && $app == *"$refused"* && $pure == *"$refused"* ]] || {
      printf 'ERROR: .hlint.yaml must let the e2e helpers print, and no other module of the app or a feature.\nE2E: %s\nApp: %s\nFeature: %s\n' "$e2e" "$app" "$pure" >&2
      exit 1
    }

# typos never says that a pattern in .typos.toml ignores too much or too little:
# a word of the letters a-f is a typo, and one with a digit is a hash. The typo
# is split so that this file has none.
[private]
_typos-hash-fault:
    #!/usr/bin/env bash
    set -euo pipefail
    found=$(printf '%s\n' 'ebe''dded' 1ba2dbe7 | nix run --inputs-from . nixpkgs#typos -- --format brief - || true)
    # shellcheck disable=SC2016 # the backticks are literal, typos prints them
    [[ $found == '-:1:1: error: `ebe''dded` should be `embedded`' ]] || {
      printf 'ERROR: .typos.toml must catch a typo of a-f letters alone, and take a hash for none. typos found:\n%s\n' "$found" >&2
      exit 1
    }

# Format all files through treefmt; pass --ci to check without writing
format *ARGS:
    nix fmt -- {{ ARGS }}

# `--inputs-from .` resolves nixpkgs through flake.lock, so this is the same
# build the `typos` flake check runs in CI. Runs unwrapped, so it sees only the
# committed .typos.toml - never the private global allowlist, exactly like CI.
#
# Spell check all files (pinned to flake.lock; identical to CI)
typos *ARGS:
    nix run --inputs-from . nixpkgs#typos -- {{ ARGS }}

# `check` also evaluates every output of every system, which takes about a
# minute; this evaluates and builds only this system's `checks`, `typos` among
# them, so it is the mid-work gate and `check` stays the final one. CI's `arm`
# job runs it, so it leaves out `not_in_ci`.
#
# Run the fast checks (lint + format + every flake check of this system CI can build)
quick-check: _static (_build-checks ".*" not_in_ci)

# The flake check only `just check` builds: it runs the real bubblewrap, and
# GitHub's runner refuses the user namespace that needs.
not_in_ci := "eval-wall"

# The checks that are no flake check and need no build.
[private]
_static: lint architecture (format "--ci") _typos-hash-fault

# Prints `All good (N)`, or every failure in full and exits nonzero, so never
# pipe it through grep. See docs/adr/0009-tech-checks.md.
#
# Run one technology's checks, every `<NAME>-*` flake check; `rest` is what no technology takes
tech NAME:
    @just {{ if NAME == "rest" { "_rest" } else { "_build-checks " + quote(NAME + "-.*") } }}

# Builds every check no technology in check.yml's matrix takes, `not_in_ci`
# aside, so a technology missing there lands here. `_beyond-checks` comes last: with `--no-build` Nix
# writes no `builtins.toFile`, and the guards in frontend/lib/passes read
# theirs back, so on an empty store the evaluation fails until a build wrote them.
[private]
_rest: && _beyond-checks
    #!/usr/bin/env bash
    set -euo pipefail
    techs=$(yq '.jobs.tech.strategy.matrix.tech - ["rest"] | join("|")' .github/workflows/check.yml)
    [ -n "$techs" ] || { echo "ERROR: no technologies in check.yml" >&2; exit 1; }
    just _build-checks ".*" "($techs)-.*|{{ not_in_ci }}"

# What CI must run that is no flake check. `--all-systems`: a pull request
# builds x86_64-linux alone, so this is where the other systems' evaluation breaks.
[private]
_beyond-checks: _static
    nix flake check --no-build --all-systems

# Check Markdown links and anchors offline, as CI does
links: (_build-checks "links")

# Check ADR references, stale ADR lines and the ADR index, as CI does
adr-refs: (_build-checks "adr-refs")

# Prints names and counts only: `--show "<case>"` runs one case and prints its
# content. Exit codes: 0 same, 1 different, 2 no verdict. An argument just itself
# refuses, such as an unknown option, exits 1 as well, with just's error. Needs
# Linux and a run store, takes minutes, and is in no CI job: apps/same-kernel.
#
# Prove that this checkout's `state` behaves like the one where it left `base`
[arg("show", long="show")]
same-kernel base="origin/main" show="":
    #!/usr/bin/env bash
    set -euo pipefail
    trap 'exit 2' ERR
    base={{ quote(base) }} show={{ quote(show) }}
    sha=$(git merge-base "$base" HEAD)
    build() { nix build -j4 --no-link --print-out-paths "$1"; }
    old=$(build "git+file://$PWD?rev=$sha#state")
    new=$(build .#state)
    tool=$(build .#same-kernel)
    short=$(git rev-parse --short "$sha")
    echo "comparing with $short" >&2
    exec "$tool/bin/same-kernel" ${show:+--show "$show"} "$old" "$new"

# CMD names a kernel runner, such as quick-test, test-<rank>-<feature>, lint or accept:
# `just kernel test-engine Engine.Store.Tsv` runs one folder's specs matching a pattern.
# The full ladder: .claude/rules/haskell.md.
#
# Run a Haskell kernel runner, such as `just kernel quick-test Run.Table`
kernel CMD *ARGS:
    nix run .#kernel-{{ CMD }} -- {{ ARGS }}

# Builds this system's checks whose name matches `pattern` and not `leave_out`:
# Nix's POSIX regex has no negation, hence two. The empty default leaves out
# nothing, as a match covers the whole name. Matching nothing fails: a typo in
# a group name must not pass with nothing built.
[private]
_build-checks pattern leave_out="":
    #!/usr/bin/env bash
    set -euo pipefail
    system=$(nix eval --impure --raw --expr builtins.currentSystem)
    names=$(nix eval --raw ".#checks.$system" --apply \
      'cs: toString (builtins.filter (n: builtins.match "{{ pattern }}" n != null && builtins.match "{{ leave_out }}" n == null) (builtins.attrNames cs))')
    [ -n "$names" ] || { echo "no checks match {{ pattern }} on $system" >&2; exit 1; }
    read -ra checks <<<"$names"
    just _build "${checks[@]/#/.#checks.$system.}" >/dev/null
    echo "All good (${#checks[@]})"

# Builds the installables and prints their store paths. A pass prints no build
# log. A failure prints nix's errors with each tail swapped for the whole `nix log`:
# `-L` would also print the passing logs, and `log-lines` is a setting only
# trusted users may change. If a `nix log` fails, nix's raw errors follow, tails
# included, so a failure never hides its error.
[positional-arguments]
[private]
_build +installables:
    #!/usr/bin/env bash
    set -euo pipefail
    errors=$(mktemp)
    trap 'rm -f "$errors"' EXIT
    nix build --no-link --print-out-paths --keep-going --quiet "$@" 2>"$errors" || {
      sed '/Last [0-9]* log lines:/,/^ *nix log \/nix\/store/d' "$errors" >&2
      log_lost=false
      # shellcheck disable=SC2013 # one store path a line, so a word is a line
      for drv in $(sed -n 's/^ *nix log //p' "$errors"); do nix log "$drv" >&2 || log_lost=true; done
      if "$log_lost"; then cat "$errors" >&2; fi
      exit 1
    }

# The ceilings, in tokens (ceil(bytes / 4)), live in frontend/budget.json
# and backends/claude-code/budget/budget.json. Above one, checks.claude-config
# and this recipe fail, naming each OVER row; `shared` is what every role loads.
#
# Print instruction, skill listing and per-agent sizes against their ceilings
skill-budget:
    #!/usr/bin/env bash
    set -euo pipefail
    system=$(nix eval --impure --raw --expr builtins.currentSystem)
    report=$(nix build --no-link --print-out-paths ".#checks.$system.claude-config.report")
    cat "$report"

# Advisory, and never part of `check`: see docs/adr/0010-mutation-testing.md.
# Writes .mutation/mutation-diff.{json,md}; tool output goes to .mutation/mutation.log.
#
# List the mutants on the lines changed since the merge-base with `base`
mutation-diff $base="origin/main":
    nix run .#mutation -- diff "$base"

# List every mutant of the mutated Python and TypeScript logic
mutation:
    nix run .#mutation -- full

# Builds six flake checks (Linux only, but for `antigravity-delivery`): each
# client's hook contract, `probe-agents-hooks` (probe.py), `probe-opencode-hooks`
# and `probe-antigravity-hooks` (probe-hooks.py of each), and what each client
# sends for every agent, `claude-delivery`, `opencode-delivery` and
# `antigravity-delivery` (apps/agent-context/delivery.nix). Run it after a Claude
# Code or any agent update.
# `--update` writes snapshot.json and each client's records from the checks' runs,
# or nothing while a text of ours does not arrive as built. `--live` runs the live
# probe on haiku with your login (live.py).
#
# Check the pinned clients: their hook contract, and what they send for every agent
[positional-arguments]
probe-agents-hooks *ARGS:
    #!/usr/bin/env bash
    set -euo pipefail
    checks=".#checks.$(nix eval --impure --raw --expr builtins.currentSystem)"
    contract=backends/claude-code/hooks/contract
    case "$*" in
      "")
        just _build "$checks".{probe-agents-hooks,probe-opencode-hooks,probe-antigravity-hooks,claude-delivery,opencode-delivery,antigravity-delivery} | xargs cat ;;
      --update)
        # All built before the first write.
        built=$(just _build "$checks".{probe-agents-hooks.observed,claude-delivery.record,opencode-delivery.record,antigravity-delivery.record})
        for path in $built; do
          case "$path" in
            *-claude-delivery-record) records=$contract/records ;;
            *-opencode-delivery-record) records=backends/opencode/records ;;
            *-antigravity-delivery-record) records=backends/antigravity/records ;;
            *) install -m 644 "$path" "$contract/snapshot.json"; continue ;;
          esac
          rm -f "$records"/*.lock
          install -m 644 -t "$records" "$path"/*.lock
        done
        echo "probe-agents-hooks: wrote $contract/{snapshot.json,records} and backends/{opencode,antigravity}/records" ;;
      *) nix run .#probe-agents-hooks -- "$@" ;;
    esac

# A name, such as `role/researcher`, `lead/plain` or `skill/qa`: prints the whole
# request the client sends for it, each part under its owner, from the first
# flavor that has it, Claude Code's first. It works while a delivery check is
# red (Linux only, see apps/agent-context/delivery.nix).
#
# `--update`: the check `agent-context` compares contexts.lock with what the
# flavors install. This prints what changed since the merge base with <ref>
# (origin/main) and the diff of those texts, then writes the lock: see
# apps/agent-context/update.sh.
#
# Print all an agent reads: `<name>`; or write contexts.lock: `--update [--base <ref>]`
[positional-arguments]
agent-context *ARGS:
    #!/usr/bin/env bash
    set -euo pipefail
    checks=".#checks.$(nix eval --impure --raw --expr builtins.currentSystem)"
    case "$#:${1:-}:${2:-}" in
      1:--update:) exec nix run "$checks.agent-context.update" -- origin/main ;;
      3:--update:--base) exec nix run "$checks.agent-context.update" -- "$3" ;;
      1:[!-]*) ;;
      *)
        echo "usage: just agent-context <name> | --update [--base <ref>]" >&2
        exit 2 ;;
    esac
    names=
    for client in claude opencode antigravity; do
      prints=$(just _build "$checks.$client-delivery.prints")
      for print in "$prints"/*/"$1.txt"; do
        if [ -e "$print" ]; then exec cat "$print"; fi
      done
      names+=$(cd "$prints" && find . -name '*.txt' | sed 's|^\./[^/]*/||; s|\.txt$||')$'\n'
    done
    echo "agent-context: no request for $1. The names:" >&2
    sort -u <<<"${names%$'\n'}" >&2
    exit 2

# In the shell-script-tests check's environment.
#
# Run one bats suite `n` times in a row, stopping at the first failure
bats-repeat file n="20":
    #!/usr/bin/env bash
    set -euo pipefail
    system=$(nix eval --impure --raw --expr builtins.currentSystem)
    # shellcheck disable=SC2016 # the inner bash expands them
    nix develop ".#checks.$system.shell-script-tests" -c bash -c \
      'for i in $(seq "$1"); do bats "$2" || { echo "failed on run $i of $1" >&2; exit 1; }; done' _ {{ n }} {{ file }}

# This builds every check through `_build-checks`, so a failing one
# prints its whole `nix log`. `nix flake check --no-build` then evaluates every
# output of every system without building a check a second time.
#
# Run all checks (quick-check + the ones CI cannot build + spell + skill budget + flake evaluation)
check: _static (_build-checks ".*") _beyond-checks
    just typos
    just skill-budget
