"""The capture commands of probe-hooks.py, on its command line. Its `script` and
`check` run on the real OpenCode, in checks.probe-opencode-hooks."""

import json
import subprocess
import sys
from pathlib import Path
from tempfile import TemporaryDirectory
from typing import cast

import pytest
from hypothesis import given, settings
from hypothesis import strategies as st

type Json = None | bool | int | float | str | list[Json] | dict[str, Json]

PROBE = Path(__file__).with_name("probe-hooks.py")

names = st.from_regex(r"[a-z]{1,6}(-[a-z]{1,6})?", fullmatch=True)


@given(
    roles=st.sets(names, max_size=5), skills=st.sets(names, max_size=3), data=st.data()
)
@settings(max_examples=25)
def test_a_plain_plan_captures_just_what_is_installed(
    roles: set[str], skills: set[str], data: st.DataObject
) -> None:
    leads = data.draw(st.sets(st.sampled_from(sorted(roles)))) if roles else set[str]()

    with TemporaryDirectory() as tmp:
        plan = plan_of(config_dir(Path(tmp), roles, leads), "plain", skills)

    assert sorted(planned_names(plan)) == sorted(
        ["lead/plain"]
        + [f"role/{role}" for role in roles]
        + [f"lead/{role}" for role in leads]
        + [f"skill/{skill}" for skill in skills]
    )


def test_a_headless_plan_captures_its_roots_under_their_own_names(
    tmp_path: Path,
) -> None:
    config = config_dir(tmp_path, {"engineer", "reviewer"}, {"engineer"})

    plan = plan_of(config, "headless", {"architect"})

    assert plan["sessions"] == [
        ["Capture lead/headless."],
        ["--agent", "engineer", "Capture lead/headless/engineer."],
        ["Capture skill/architect."],
    ]


def test_a_role_that_leads_runs_on_the_leads_model(tmp_path: Path) -> None:
    config = config_dir(tmp_path, {"engineer", "reviewer"}, {"engineer"})

    agents = cast("list[dict[str, Json]]", plan_of(config, "plain", set())["agents"])

    models = {agent["match"]: agent["model"] for agent in agents}
    assert models["Capture role/engineer."] == "the-lead"
    assert models["Capture role/reviewer."] == "the-worker"


def test_a_full_set_of_captures_passes(tmp_path: Path) -> None:
    captures = full_set(tmp_path)

    assert check(tmp_path, captures) == (0, "")


def test_a_lost_capture_fails_naming_it(tmp_path: Path) -> None:
    captures = full_set(tmp_path)
    (captures / "role/reviewer.json").unlink()

    code, stderr = check(tmp_path, captures)

    assert code == 1
    assert "no capture of role/reviewer" in stderr


@pytest.mark.parametrize("times", [0, 2])
def test_a_sent_text_not_held_exactly_once_fails_naming_it(
    tmp_path: Path, times: int
) -> None:
    captures = full_set(tmp_path)
    file = captures / "role/reviewer.json"
    capture = cast("dict[str, Json]", json.loads(file.read_text()))
    texts = [{"role": "user", "text": "Capture role/reviewer."}] * times
    _ = file.write_text(json.dumps(capture | {"messages": texts}))

    code, stderr = check(tmp_path, captures)

    assert code == 1
    assert (
        f"role/reviewer holds {times} times, not once: Capture role/reviewer." in stderr
    )


def config_dir(root: Path, roles: set[str], leads: set[str]) -> Path:
    config = root / "config"
    for folder, stems in (("agents", roles), ("lead", leads)):
        (config / folder).mkdir(parents=True)
        for stem in stems:
            _ = (config / folder / f"{stem}.md").write_text("prose")
    return config


def plan_of(config: Path, root: str, skills: set[str]) -> dict[str, Json]:
    given_skills = json.dumps(sorted(skills))
    done = probe(
        "capture-plan", "toy", str(config), root, given_skills, "the-lead", "the-worker"
    )
    assert done.returncode == 0, done.stderr
    return cast("dict[str, Json]", json.loads(done.stdout))


def planned(plan: dict[str, Json]) -> list[dict[str, Json]]:
    agents = cast("list[dict[str, dict[str, Json]]]", plan["agents"])
    return [agent["capture"] for agent in agents if "capture" in agent]


def planned_names(plan: dict[str, Json]) -> list[str]:
    return [cast("str", capture["name"]) for capture in planned(plan)]


def full_set(tmp_path: Path) -> Path:
    """The plan of a small flavor in tmp_path/plan.json, and a capture of each
    name: its texts sent, each inside a longer one, as the client does."""
    config = config_dir(tmp_path, {"engineer", "reviewer"}, {"engineer"})
    plan = plan_of(config, "plain", {"architect"})
    _ = (tmp_path / "plan.json").write_text(json.dumps(plan))
    captures = tmp_path / "captures"
    for capture in planned(plan):
        sent = cast("list[dict[str, str]]", capture["sent"])
        messages = [{"role": "user", "text": f"Now: {s['text']}\nGo."} for s in sent]
        file = captures / f"{capture['name']}.json"
        file.parent.mkdir(parents=True, exist_ok=True)
        _ = file.write_text(
            json.dumps(
                capture | {"system": ["prose"], "messages": messages, "tools": []}
            )
        )
    return captures


def check(tmp_path: Path, captures: Path) -> tuple[int, str]:
    done = probe("capture-check", str(tmp_path / "plan.json"), str(captures))
    return done.returncode, done.stderr


def probe(*args: str) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        [sys.executable, "-I", str(PROBE), *args],
        capture_output=True,
        text=True,
        check=False,
    )
