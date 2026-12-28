"""What every test in the repository gets, whichever folder pytest runs.

Hypothesis's deadline is off. The deadline is a wall-clock timer: a loaded
shared CI box trips it, and that is not a test result. Hypothesis's own `ci`
profile would turn it off, but it keys on the CI env var, which the nix sandbox
does not set. pytest imports this conftest before any test module, so each
`@settings(...)` inherits it.

`bash_commands` gets the shfmt from SHFMT. A guard's build substitutes its path
(guards/default.nix); a test reads the source, so it takes the one python-tests
and the dev shell export. Without it a run that collects a folder in
NEEDS_SHFMT stops with an error, and any other runs.
"""

import os
from pathlib import Path

import bash_commands
import pytest
from hypothesis import settings

ROOT = Path(__file__).parent
NEEDS_SHFMT = (ROOT / "frontend", ROOT / "backends/claude-code/analyze")

settings.register_profile("no-deadline", deadline=None)
settings.load_profile("no-deadline")

if shfmt := os.environ.get("SHFMT"):
    bash_commands.SHFMT = shfmt


def pytest_collection_modifyitems(items: list[pytest.Item]) -> None:
    if not os.environ.get("SHFMT") and any(
        item.path.is_relative_to(folder) for item in items for folder in NEEDS_SHFMT
    ):
        raise pytest.UsageError(
            "SHFMT is unset: run pytest in `nix develop .#dev`, or set SHFMT to a shfmt binary"
        )
