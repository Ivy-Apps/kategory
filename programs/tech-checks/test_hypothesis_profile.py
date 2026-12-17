"""The root conftest.py's Hypothesis profile reaches every test."""

from hypothesis import settings


def test_hypothesis_runs_without_a_deadline() -> None:
    assert settings().deadline is None  # pyright: ignore[reportUnknownMemberType]
