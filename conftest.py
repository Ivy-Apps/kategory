"""Turns Hypothesis's deadline off for every test in the repository.

The deadline is a wall-clock timer: a loaded shared CI box trips it, and that
is not a test result. Hypothesis's own `ci` profile would turn it off, but it
keys on the CI env var, which the nix sandbox does not set. pytest imports
this conftest before any test module, so each `@settings(...)` inherits it.
"""

from hypothesis import settings

settings.register_profile("no-deadline", deadline=None)
settings.load_profile("no-deadline")
