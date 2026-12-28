"""The pr-review workflow's helper: one subcommand per step that needs one.

- provider-env --lead M --worker M: prints the env var the models' provider
  reads its key from.
- redact --env NAME... --out DIR PATH...: copies each PATH into the new DIR
  with every named env value blanked, and fails closed: a copy that still
  holds a value is deleted. A kernel store's copy also loses each denied
  call's command and denial reason. Symbolic links are dropped, never followed.

Exits 2 on a usage error, 1 when a copy still held a value or on any other
failure: then upload no copy.

Runs on the GitHub runner's python3, 3.12, as `python3 -I`: stdlib only, and no
API newer than 3.12.
"""

import argparse
import os
import shutil
import sqlite3
import sys
from collections.abc import Iterable, Mapping, Sequence
from contextlib import closing
from dataclasses import dataclass
from pathlib import Path

# The env var each provider's key lives in, as OpenCode reads it.
PROVIDER_KEYS = {
    "deepseek": "DEEPSEEK_API_KEY",
    "anthropic": "ANTHROPIC_API_KEY",
    "openai": "OPENAI_API_KEY",
    "openrouter": "OPENROUTER_API_KEY",
}

SQLITE_HEADER = b"SQLite format 3\x00"

# What a denied call's texts become: OpenTelemetry's word for a redacted value.
REDACTED = "REDACTED"


class UsageError(Exception):
    """A wrong argument or a malformed input: exit 2."""


@dataclass(frozen=True)
class ProviderEnv:
    lead: str
    worker: str


@dataclass(frozen=True)
class Redact:
    names: tuple[str, ...]
    out: Path
    paths: tuple[Path, ...]


type Command = ProviderEnv | Redact


def main(argv: Sequence[str] | None = None) -> int:
    try:
        match parse_command(argv):
            case ProviderEnv(lead, worker):
                print(provider_key(lead, worker))
            case Redact(names, out, paths):
                return redact_command(names, out, paths)
    except UsageError as error:
        print(f"post.py: {error}", file=sys.stderr)
        return 2
    return 0


class Args(argparse.Namespace):
    command: str = ""
    lead: str = ""
    worker: str = ""
    env: list[str] | None = None
    out: Path = Path()
    paths: list[Path] | None = None


def parse_command(argv: Sequence[str] | None) -> Command:
    parser = argparse.ArgumentParser(
        prog="post.py",
        description=__doc__,
        formatter_class=argparse.RawDescriptionHelpFormatter,
    )
    commands = parser.add_subparsers(dest="command", required=True)
    provider = commands.add_parser("provider-env")
    _ = provider.add_argument("--lead", required=True)
    _ = provider.add_argument("--worker", required=True)
    redact_ = commands.add_parser("redact")
    _ = redact_.add_argument("--env", action="append", required=True)
    _ = redact_.add_argument("--out", type=Path, required=True)
    _ = redact_.add_argument("paths", type=Path, nargs="+")
    args = parser.parse_args(argv, namespace=Args())
    match args.command:
        case "provider-env":
            return ProviderEnv(args.lead, args.worker)
        case "redact":
            return Redact(tuple(args.env or ()), args.out, tuple(args.paths or ()))
        case other:
            raise AssertionError(f"argparse knows no subcommand {other!r}")


# provider-env


def provider_key(lead: str, worker: str) -> str:
    """The env var both models' provider reads its key from. One key serves
    both, so their providers must match."""
    lead_provider, worker_provider = provider(lead), provider(worker)
    if lead_provider != worker_provider:
        raise UsageError(
            f"the lead model's provider {lead_provider!r} differs from the worker model's {worker_provider!r}: one api-key serves both"
        )
    match PROVIDER_KEYS.get(lead_provider):
        case None:
            raise UsageError(
                f"unknown provider {lead_provider!r}: use one of {', '.join(PROVIDER_KEYS)}"
            )
        case key:
            return key


def provider(model: str) -> str:
    """The text before the first `/`: openrouter's ids hold two."""
    match model.split("/", 1):
        case [name, _] if name:
            return name
        case _:
            raise UsageError(f"model {model!r} is not provider/model")


# redact


def redact_command(names: Sequence[str], out: Path, paths: Sequence[Path]) -> int:
    leaked = redact(paths, secrets(names, os.environ), out)
    if not leaked:
        return 0
    print(
        "post.py: a secret is still in these copies, now deleted: "
        + ", ".join(str(path) for path in leaked),
        file=sys.stderr,
    )
    return 1


def secrets(names: Iterable[str], environ: Mapping[str, str]) -> tuple[str, ...]:
    """The named env values, longest first so none is cut inside another. An
    unset name is a usage error, never skipped: a typo would leak its value."""
    missing = [name for name in names if name not in environ]
    if missing:
        raise UsageError(f"no env var {', '.join(missing)} to redact")
    return tuple(
        sorted({environ[name] for name in names} - {""}, key=len, reverse=True)
    )


def redact(paths: Sequence[Path], values: Sequence[str], out: Path) -> list[Path]:
    """Copies each path, a file or a directory, to `out`/<its name>, and
    replaces every value in the copies with as many `*`, and the texts of a
    kernel store's denied calls with REDACTED. A link, given or inside a
    directory, is dropped. Returns the copies a value is still in, each
    deleted. Raises when a denied call's text cannot be replaced: `out` may
    then hold it."""
    out.mkdir()
    for path in paths:
        stage(path, out / path.name)
    for file in files(out):
        scrub(file, values)
    # After every connection closed: a -wal or -shm still beside a database
    # is scanned too.
    leaked = [file for file in files(out) if holds(file, values)]
    for file in leaked:
        file.unlink()
    return leaked


def stage(source: Path, target: Path) -> None:
    """A link is never followed: its target may be any file on the runner,
    outside what the caller named, and a dangling one would fail the copy."""
    if source.is_symlink():
        return
    if source.is_dir():
        _ = shutil.copytree(source, target, ignore=links, copy_function=copy_file)
    else:
        _ = copy_file(source, target)


def links(directory: str, names: list[str]) -> set[str]:
    """copytree's `ignore`: the names in `directory` that are links."""
    return {name for name in names if Path(directory, name).is_symlink()}


def copy_file(source: str | Path, target: str | Path) -> Path:
    """A database by SQLite's backup, which reads its -wal as well; any other
    file byte for byte."""
    if is_sqlite(Path(source)):
        uri = f"{Path(source).absolute().as_uri()}?mode=ro"
        with (
            closing(sqlite3.connect(uri, uri=True)) as live,
            closing(sqlite3.connect(target)) as copy,
        ):
            live.backup(copy)
    else:
        _ = shutil.copyfile(source, target)
    return Path(target)


def files(directory: Path) -> list[Path]:
    return sorted(path for path in directory.rglob("*") if path.is_file())


def is_sqlite(path: Path) -> bool:
    with path.open("rb") as file:
        return file.read(len(SQLITE_HEADER)) == SQLITE_HEADER


def scrub(file: Path, values: Sequence[str]) -> None:
    if is_sqlite(file):
        scrub_sqlite(file, values)
    else:
        scrub_bytes(file, values)


def scrub_bytes(file: Path, values: Sequence[str]) -> None:
    data = file.read_bytes()
    redacted = data
    for value in values:
        encoded = value.encode()
        redacted = redacted.replace(encoded, b"*" * len(encoded))
    if redacted != data:
        _ = file.write_bytes(redacted)


def scrub_sqlite(file: Path, values: Sequence[str]) -> None:
    """Replaces each value in every text cell of every table, and the texts of
    denied calls, or raises with neither done. A backup of a
    WAL database stays WAL, so the copy leaves it first: its pages then reach
    the file itself, and VACUUM rewrites the freed ones. The triggers are
    dropped meanwhile, since the kernel's append-only tables abort an UPDATE.
    A value in a blob, a number or the schema is left for `holds`."""
    with closing(sqlite3.connect(file, isolation_level=None)) as db:
        _ = db.execute("PRAGMA journal_mode=DELETE")
        triggers: list[tuple[str, str]] = db.execute(
            "SELECT name, sql FROM sqlite_master WHERE type = 'trigger'"
        ).fetchall()
        tables: list[tuple[str]] = db.execute(
            "SELECT name FROM sqlite_master WHERE type = 'table' AND name NOT LIKE 'sqlite\\_%' ESCAPE '\\'"
        ).fetchall()
        _ = db.execute("BEGIN")
        for name, _sql in triggers:
            _ = db.execute(f"DROP TRIGGER {quoted(name)}")
        for (table,) in tables:
            columns: list[tuple[int, str, str, int, object, int]] = db.execute(
                f"PRAGMA table_info({quoted(table)})"
            ).fetchall()
            for _cid, column, *_ in columns:
                cell = quoted(column)
                for value in values:
                    _ = db.execute(
                        # Identifiers from the file's own schema, quoted; the value is bound.
                        # Plain `?` alone: some Python 3.12 releases warn on `?1` given a sequence.
                        f"UPDATE {quoted(table)} SET {cell} = replace({cell}, ?, ?) WHERE typeof({cell}) = 'text' AND instr({cell}, ?) > 0",  # noqa: S608
                        (value, "*" * len(value), value),
                    )
        scrub_denied_calls(db, [table for (table,) in tables])
        for _name, sql in triggers:
            _ = db.execute(sql)
        _ = db.execute("COMMIT")
        _ = db.execute("VACUUM")


def scrub_denied_calls(db: sqlite3.Connection, tables: Sequence[str]) -> None:
    """Replaces the command and the denial reason of each denied call in a
    kernel store's log: a blocked command may hold a secret no env var names.
    The keys stay, since the kernel cannot read the event without them. Then
    checks each row by its shape, so a renamed key raises: `holds` cannot look
    for these texts, as a short one is in clean pages too."""
    if "events" not in tables:
        return
    columns: list[tuple[int, str, str, int, object, int]] = db.execute(
        "PRAGMA table_info(events)"
    ).fetchall()
    if not {"type", "data"} <= {name for _cid, name, *_ in columns}:
        return
    _ = db.execute(
        "UPDATE events SET data = json_replace(data, '$.denied.command', ?, '$.denial_reason', ?) WHERE type = 'tool_denied'",
        (REDACTED, REDACTED),
    )
    # Only a call of kind `other` has no command.
    unclean: list[tuple[int]] = db.execute(
        "SELECT rowid FROM events WHERE type = 'tool_denied' AND (json_extract(data, '$.denial_reason') IS NOT ? OR (json_extract(data, '$.denied.kind') IS NOT 'other' AND json_extract(data, '$.denied.command') IS NOT ?))",
        (REDACTED, REDACTED),
    ).fetchall()
    if unclean:
        raise RuntimeError(
            f"{len(unclean)} denied call(s) hold a text under an unknown key"
        )


def quoted(identifier: str) -> str:
    return '"' + identifier.replace('"', '""') + '"'


def holds(file: Path, values: Sequence[str]) -> bool:
    """Whether the file still holds a value. SQLite splits a long cell
    across overflow pages, so a value cut at a page edge is in no run of the
    file's bytes: a database is queried cell by cell as well."""
    return holds_any(file.read_bytes(), values) or (
        is_sqlite(file) and cells_hold_any(file, values)
    )


def holds_any(data: bytes, values: Iterable[str]) -> bool:
    return any(value.encode() in data for value in values)


def cells_hold_any(file: Path, values: Sequence[str]) -> bool:
    """Whether a cell of any type, in any table or the schema, holds a value."""
    uri = f"{file.absolute().as_uri()}?mode=ro"
    with closing(sqlite3.connect(uri, uri=True)) as db:
        tables: list[tuple[str]] = db.execute(
            "SELECT name FROM sqlite_master WHERE type = 'table' UNION ALL SELECT 'sqlite_master'"
        ).fetchall()
        for (table,) in tables:
            columns: list[tuple[int, str, str, int, object, int]] = db.execute(
                f"PRAGMA table_info({quoted(table)})"
            ).fetchall()
            for _cid, column, *_ in columns:
                cell = quoted(column)
                for value in values:
                    # Identifiers from the file's own schema, quoted; the value is bound.
                    query = f"SELECT 1 FROM {quoted(table)} WHERE instr(CAST({cell} AS BLOB), CAST(? AS BLOB)) > 0 LIMIT 1"  # noqa: S608
                    if db.execute(query, (value,)).fetchone() is not None:
                        return True
    return False


if __name__ == "__main__":
    sys.exit(main())
