"""The capture commands of probe-hooks.py, on its command line. Its `script` and
`check` run on the real OpenCode, in checks.probe-opencode-hooks."""

import json
import subprocess
import sys
from pathlib import Path
from typing import cast

import pytest
from hypothesis import given, settings
from hypothesis import strategies as st

type Json = None | bool | int | float | str | list[Json] | dict[str, Json]

PROBE = Path(__file__).with_name("probe-hooks.py")

stems = st.from_regex(r"[a-z]{1,6}(-[a-z]{1,6})?", fullmatch=True)


# A small flavor's: a role that leads, one that does not, a skill that leads a
# flow and one that does not.
NAMES = [
    "lead/plain",
    "lead/engineer",
    "role/engineer",
    "role/reviewer",
    "skill/architect",
    "skill/qa",
]


@given(
    captures=st.sets(
        st.just("lead/plain")
        | st.just("lead/headless")
        | st.builds(
            "/".join,
            st.tuples(
                st.sampled_from(["lead", "lead/headless", "role", "skill"]), stems
            ),
        )
    )
)
@settings(max_examples=25)
def test_a_plan_captures_just_the_names_it_is_given(captures: set[str]) -> None:
    plan = plan_of(sorted(captures))

    names = [cast("str", capture["name"]) for capture in planned(plan)]
    assert sorted(names) == sorted(captures)


def test_each_root_has_a_session_and_the_roles_share_one() -> None:
    plan = plan_of([*NAMES, "lead/headless", "lead/headless/engineer"])

    assert plan["sessions"] == [
        ["Capture lead/plain."],
        ["--agent", "engineer", "Capture lead/engineer."],
        ["Capture skill/architect."],
        ["Capture skill/qa."],
        ["Capture lead/headless."],
        ["--agent", "engineer", "Capture lead/headless/engineer."],
        ["Spawn every role."],
    ]


def test_a_name_of_no_known_kind_fails_naming_it() -> None:
    done = probe("capture-plan", "toy", '["hook/stop"]', "the-lead", "the-worker")

    assert done.returncode == 1
    assert "no way to capture hook/stop" in done.stderr


def test_a_role_that_leads_runs_on_the_leads_model() -> None:
    agents = cast("list[dict[str, Json]]", plan_of(NAMES)["agents"])

    models = {agent["match"]: agent["model"] for agent in agents}
    assert models["Capture role/engineer."] == "the-lead"
    assert models["Capture role/reviewer."] == "the-worker"


def test_a_role_that_leads_a_headless_flavor_runs_on_the_leads_model() -> None:
    names = ["lead/headless", "lead/headless/engineer", "role/engineer"]
    agents = cast("list[dict[str, Json]]", plan_of(names)["agents"])

    models = {agent["match"]: agent["model"] for agent in agents}
    assert models["Capture role/engineer."] == "the-lead"


def test_the_kernels_line_is_sent_just_where_a_flow_begins() -> None:
    kernels = {
        cast("str", capture["name"])
        for capture in planned(plan_of(NAMES))
        for sent in cast("list[dict[str, str]]", capture["sent"])
        if sent["owner"] == "kernel"
    }

    assert kernels == {"role/engineer", "skill/architect"}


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


def plan_of(names: list[str]) -> dict[str, Json]:
    done = probe("capture-plan", "toy", json.dumps(names), "the-lead", "the-worker")
    assert done.returncode == 0, done.stderr
    return cast("dict[str, Json]", json.loads(done.stdout))


def planned(plan: dict[str, Json]) -> list[dict[str, Json]]:
    agents = cast("list[dict[str, dict[str, Json]]]", plan["agents"])
    return [agent["capture"] for agent in agents if "capture" in agent]


def full_set(tmp_path: Path) -> Path:
    """The plan of NAMES in tmp_path/plan.json, and a capture of each name: its
    texts sent, each inside a longer one, as the client does."""
    plan = plan_of(NAMES)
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
