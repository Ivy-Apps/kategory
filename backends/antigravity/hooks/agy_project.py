"""Where agy 1.6.5 thinks a project begins, which no payload and no flag holds."""

from pathlib import Path


def project_root(cwd: Path) -> Path:
    """The nearest folder up from `cwd` that holds a repository, else `cwd`. A
    link is not followed. agy reads a role's `//CLAUDE.md` there, and looks for a
    project's own agents from `cwd` up to it."""
    folders = (cwd, *cwd.parents)
    return next((folder for folder in folders if _holds_a_repository(folder)), cwd)


def _holds_a_repository(folder: Path) -> bool:
    git = folder / ".git"
    # A linked worktree's `.git` is a file. A `.git` folder with no HEAD is none.
    return git.is_file() or (git / "HEAD").exists() or (folder / ".jj").is_dir()
