"""The folder agy takes as the project's root. Each case was run on agy 1.6.5."""

from pathlib import Path

import pytest
from agy_project import project_root


def planted(root: Path, file: str) -> Path:
    """`root`/project/sub/deep, with `file` in project/sub."""
    deep = root / "project" / "sub" / "deep"
    deep.mkdir(parents=True)
    _ = (root / "project" / ".git").write_text("gitdir: elsewhere\n")
    marker = root / "project" / "sub" / file
    marker.parent.mkdir(parents=True, exist_ok=True)
    _ = marker.write_text("")
    return deep


@pytest.mark.parametrize("file", [".git", ".git/HEAD", ".jj/repo/store"])
def test_a_repository_is_the_root(tmp_path: Path, file: str) -> None:
    deep = planted(tmp_path, file)

    assert project_root(deep) == tmp_path / "project" / "sub"


@pytest.mark.parametrize("file", [".git/config", ".jj", ".hg/store"])
def test_what_is_no_repository_is_passed_over(tmp_path: Path, file: str) -> None:
    deep = planted(tmp_path, file)

    assert project_root(deep) == tmp_path / "project"


def test_the_start_folder_itself_can_be_the_root(tmp_path: Path) -> None:
    _ = planted(tmp_path, "README.md")

    assert project_root(tmp_path / "project") == tmp_path / "project"


def test_outside_any_repository_the_root_is_the_start_folder(tmp_path: Path) -> None:
    folder = tmp_path / "a" / "b"
    folder.mkdir(parents=True)

    assert project_root(folder) == folder
