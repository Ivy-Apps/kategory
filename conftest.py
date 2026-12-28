"""What every test in the repository gets, whichever folder pytest runs.

Hypothesis's deadline is off. The deadline is a wall-clock timer: a loaded
shared CI box trips it, and that is not a test result. Hypothesis's own `ci`
profile would turn it off, but it keys on the CI env var, which the nix sandbox
does not set. pytest imports this conftest before any test module, so each
`@settings(...)` inherits it.

`bash_commands` gets the shfmt from SHFMT. A guard's build substitutes its path
(guards/default.nix); a test reads the source, so it takes the one python-tests
and the dev shell export. Without it the tests that parse a command fail, and
all others run.
"""

import os
import warnings

import bash_commands
from hypothesis import settings

settings.register_profile("no-deadline", deadline=None)
settings.load_profile("no-deadline")

match os.environ.get("SHFMT"):
    case None:
        warnings.warn(
            "SHFMT is unset: run pytest in `nix develop .#dev`, or set SHFMT to a shfmt binary",
            stacklevel=1,
        )
    case shfmt:
        bash_commands.SHFMT = shfmt
