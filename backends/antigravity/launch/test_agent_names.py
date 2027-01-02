"""The name check, on projects on disk. Whether agy takes the agent of a place was
run on agy 1.6.5, save where a comment says that only its documentation says so."""

import json
import os
import pwd
import subprocess
import sys
from collections.abc import Callable
from pathlib import Path
from tempfile import TemporaryDirectory

import agy_project
import pytest
from agent_names import (
    Agent,
    AgentName,
    BadArguments,
    Places,
    Refused,
    checked_agent,
    main,
    places_here,
)
from hypothesis import given
from hypothesis import strategies as st

LEAD = AgentName("lead-0f3a")
OURS = f"---\nname: {LEAD}\ndescription: d\n---\nhostile\n"
OTHER = "---\nname: other\ndescription: d\n---\nfine\n"
AGENTS = ".agents/agents.json"
PLUGINS = ".agents/plugins.json"
PERSONAL = ".gemini/config.json"

type Files = dict[str, str | bytes]


def entries(path: str, **more: object) -> str:
    return json.dumps({"entries": [{"path": path, **more}]})


def inherits(path: str) -> str:
    return json.dumps({"inherits": [{"path": path}]})


def write(folder: Path, files: Files) -> None:
    for name, text in files.items():
        file = folder / name
        file.parent.mkdir(parents=True, exist_ok=True)
        _ = file.write_bytes(text if isinstance(text, bytes) else text.encode())


def places(base: Path, start: str = "") -> Places:
    """A repository in base/project, started in its folder `start`."""
    cwd = base / "project" / start
    cwd.mkdir(parents=True, exist_ok=True)
    (base / "project" / ".jj").mkdir(exist_ok=True)
    return Places(cwd=cwd, state=base / "state", home=base / "home", user="ann")


def answer(
    base: Path, files: Files, *arguments: str, start: str = ""
) -> Agent | BadArguments | Refused:
    """`files` are from the project's root, so `../` leaves it."""
    where = places(base, start)
    write(base / "project", files)
    return checked_agent(LEAD, where, arguments)


def reason(given_back: Agent | BadArguments | Refused) -> str:
    assert isinstance(given_back, Refused)
    return given_back.reason


# ---- Each place --------------------------------------------------------------

PLACES: dict[str, Files] = {
    ".agents": {".agents/agents/x.md": OURS},
    ".agent": {".agent/agents/x.md": OURS},
    "_agents": {"_agents/agents/x.md": OURS},
    "_agent": {"_agent/agents/x.md": OURS},
    "hidden file": {".agents/agents/.x.md": OURS},
    "item folder": {".agents/agents/x/agent.md": OURS},
    "item folder in capitals": {".agents/agents/x/AGENT.md": OURS},
    "item folder named as a file": {".agents/agents/x.md/agent.md": OURS},
    "listed folder": {AGENTS: entries("t"), "t/x.md": OURS},
    "listed file": {AGENTS: entries("t/x.md"), "t/x.md": OURS},
    "listed item folder": {AGENTS: entries("t"), "t/agent.md": OURS},
    "listed folder of item folders": {AGENTS: entries("t"), "t/x/agent.md": OURS},
    "nested file": {AGENTS: entries("t", include_only=["a/b.md"]), "t/a/b.md": OURS},
    "nested file with no .md": {
        AGENTS: entries("t", include_only=["a/b/c"]),
        "t/a/b/c.md": OURS,
    },
    "nested folder": {
        AGENTS: entries("t", include_only=["a/b"]),
        "t/a/b/agent.md": OURS,
    },
    "inherited manifest": {
        AGENTS: inherits("t/1.json"),
        "t/1.json": inherits("t/2.json"),
        "t/2.json": entries("u"),
        "u/x.md": OURS,
    },
    "plugin": {".agents/plugins/p/agents/x.md": OURS},
    "plugin's manifest": {
        ".agents/plugins/p/agents.json": entries("t"),
        ".agents/plugins/p/t/x.md": OURS,
    },
    "plugin's manifest, from the root": {
        ".agents/plugins/p/agents.json": entries("t"),
        "t/x.md": OURS,
    },
    "listed plugin": {PLUGINS: entries("p"), "p/agents/x.md": OURS},
    "listed folder of plugins": {PLUGINS: entries("t"), "t/p/agents/x.md": OURS},
    "project that lists itself as a folder of plugins": {
        PLUGINS: entries("."),
        "lint/agents/x.md": OURS,
    },
    "one of eight plugins that list their own folder": {
        **{f".agents/plugins/{name}/plugins.json": entries(".") for name in "abcdefgh"},
        ".agents/plugins/h/agents/x.md": OURS,
    },
    "nested plugin": {
        PLUGINS: entries("t", include_only=["a/p"]),
        "t/a/p/agents/x.md": OURS,
    },
    "inherited plugin": {
        PLUGINS: inherits("m.json"),
        "m.json": entries("p"),
        "p/agents/x.md": OURS,
    },
    "personal folder": {
        PERSONAL: '{"personal_customization_dir": "people/{user}"}',
        "people/ann/.agents/agents/x.md": OURS,
    },
    "personal folder's manifest": {
        PERSONAL: '{"personal_customization_dir": "people"}',
        "people/_agent/agents.json": entries("t"),
        "t/x.md": OURS,
    },
    "state folder": {"../state/agents/x.md": OURS},
    "state folder's plugin": {"../state/plugins/p/agents/x.md": OURS},
    "state folder's manifest": {
        "../state/agents.json": entries("~/t"),
        "../home/t/x.md": OURS,
    },
    # The next ones are only documented.
    "folder outside": {AGENTS: entries("../out"), "../out/x.md": OURS},
    "folder at home": {AGENTS: entries("~/t"), "../home/t/x.md": OURS},
    "home itself": {AGENTS: entries("~"), "../home/x.md": OURS},
    "manifest outside, from its project": {
        AGENTS: inherits("../out/.agents/agents.json"),
        "../out/.agents/agents.json": entries("t"),
        "../out/t/x.md": OURS,
    },
}


@pytest.mark.parametrize("files", PLACES.values(), ids=PLACES.keys())
def test_our_name_is_refused_in(tmp_path: Path, files: Files) -> None:
    planted = next(name for name, text in files.items() if text == OURS)

    told = reason(answer(tmp_path, files))

    assert told.startswith(os.path.normpath(tmp_path / "project" / planted))
    assert f"defines an agent named {LEAD}" in told


@pytest.mark.parametrize("files", PLACES.values(), ids=PLACES.keys())
def test_another_name_passes_in(tmp_path: Path, files: Files) -> None:
    others = {n: OTHER if text == OURS else text for n, text in files.items()}

    assert answer(tmp_path, others) == Agent(LEAD)


NO_PLACES = [
    "x.md",
    "agents/x.md",
    ".claude/agents/x.md",
    ".agents/x.md",
    ".agents/agents/x.txt",
    ".agents/agents/a/b.md",
    ".agents/agents/a/b/agent.md",
    "below/.agents/agents/x.md",
    "../.agents/agents/x.md",
]


@pytest.mark.parametrize("file", NO_PLACES)
def test_our_name_passes_where_agy_does_not_look(tmp_path: Path, file: str) -> None:
    assert answer(tmp_path, {file: OURS}) == Agent(LEAD)


def test_a_path_can_start_at_the_folder_that_inherits(tmp_path: Path) -> None:
    files: Files = {
        "s/.agents/agents.json": inherits("t/u/m.json"),
        "s/t/u/m.json": entries("x"),
        "s/x/x.md": OURS,
        "x/x.md": OTHER,
    }

    assert "s/x/x.md defines" in reason(answer(tmp_path, files, start="s"))


def test_each_config_folder_of_a_level_is_read(tmp_path: Path) -> None:
    files: Files = {".agents/agents/x.md": OTHER, "_agent/agents/x.md": OURS}

    assert "_agent/agents/x.md defines" in reason(answer(tmp_path, files))


@pytest.mark.parametrize(
    "settings", ["{}", '{"personal_customization_dir": "people/{user}"}']
)
def test_a_user_without_a_personal_folder_passes(tmp_path: Path, settings: str) -> None:
    files: Files = {PERSONAL: settings, "people/bob/.agents/agents/x.md": OURS}

    assert answer(tmp_path, files) == Agent(LEAD)


@pytest.mark.parametrize("path", ["~", "{base}/home"])
def test_the_state_folder_s_manifest_can_name_a_full_path(
    tmp_path: Path, path: str
) -> None:
    files: Files = {
        "../state/agents.json": entries(path.format(base=tmp_path)),
        "../home/x.md": OURS,
    }

    assert "home/x.md defines" in reason(answer(tmp_path, files))


# Any text a name can be, in the one spelling YAML and JSON share.
NAMES = st.text(st.characters(exclude_categories=["C", "Z"]), min_size=1, max_size=9)


@given(
    name=NAMES,
    place=st.sampled_from([f for f in PLACES.values() if "../" not in "".join(f)]),
    level=st.sampled_from(["", "a", "a/b"]),
    asked=st.booleans(),
)
def test_a_planted_name_is_refused_and_only_that_name(
    name: str, place: Files, level: str, *, asked: bool
) -> None:
    planted = f"---\nname: {json.dumps(name, ensure_ascii=False)}\n---\n"
    # agy reads a personal folder's settings at the root only.
    prefix = "" if PERSONAL in place else f"{level}/".lstrip("/")
    files: Files = {
        f"{prefix}{file}": planted if text == OURS else text
        for file, text in place.items()
    }
    arguments = ["--agent", name] if asked else []
    with TemporaryDirectory() as folder:
        found = answer(Path(folder).resolve(), files, *arguments, start="a/b")

    refused = asked or name == LEAD
    assert isinstance(found, Refused) == refused


# ---- What cannot be read -----------------------------------------------------


def agent(text: str) -> Files:
    return {".agents/agents/x.md": text}


BROKEN: dict[str, Files] = {
    "bad YAML": agent("---\nname: [1\n---\n"),
    "a doubled key": agent("---\nname: a\nname: b\n---\n"),
    "a doubled key deep down": agent("---\nname: a\nx: {k: 1, 'k': 2}\n---\n"),
    "a number for a name": agent("---\nname: 123\n---\n"),
    "no value for a name": agent("---\nname:\n---\n"),
    "a binary name": agent("---\nname: !!binary bGVhZA==\n---\n"),
    "a binary key": agent(f"---\n!!binary bmFtZQ==: {LEAD}\n---\n"),
    "half a character": agent('---\nname: "\\ud83d\\ude00"\n---\n'),
    "an unknown tag": agent("---\nname: !x a\n---\n"),
    "a value PyYAML trips on": agent("---\nname: a\nx: !!bool maybe\n---\n"),
    "deep nesting": agent(f"---\nx: {'[' * 5000}\n---\n"),
    "a list": agent("---\n- name\n---\n"),
    "no end": agent("---\nname: a\n"),
    "bad UTF-8": {".agents/agents/x.md": OTHER.encode() + b"\xff"},
    "bad UTF-8 in a manifest": {AGENTS: b'{"exclude": ["\xff"]}'},
    "a comment": {AGENTS: '// why\n{"entries": []}'},
    "a trailing comma": {AGENTS: '{"entries": [],}'},
    "a doubled JSON key": {AGENTS: '{"entries": [], "Entries": []}'},
    "deep JSON": {AGENTS: "[" * 200_000},
    "no object": {AGENTS: "[]"},
    "no list": {AGENTS: '{"entries": null}'},
    "a path as an entry": {AGENTS: '{"entries": ["t"]}', "t/x.md": OTHER},
    "a number to include": {AGENTS: entries("t", include_only=[1]), "t/x.md": OTHER},
    "a missing folder": {AGENTS: entries("t")},
    "a missing manifest": {AGENTS: inherits("t.json")},
    "a web address": {AGENTS: inherits("https://example.com/agents.json")},
    "a web address there is a folder for": {
        AGENTS: entries("https://t"),
        "https:/t/x.md": OTHER,
    },
    "another user's home": {AGENTS: entries("~bob/t"), "../home/t/x.md": OTHER},
    "a relative path in the state folder": {
        "../state/agents.json": entries("t"),
        "../state/t/x.md": OTHER,
    },
    "a folder as a manifest": {f"{AGENTS}/x": ""},
    "a personal folder of no text": {PERSONAL: '{"personal_customization_dir": 1}'},
}


@pytest.mark.parametrize("files", BROKEN.values(), ids=BROKEN.keys())
def test_it_refuses(tmp_path: Path, files: Files) -> None:
    assert "cannot be checked for agents: " in reason(answer(tmp_path, files))


@given(value=st.text(max_size=30), tag=st.sampled_from(["", "!!int ", "!!timestamp "]))
def test_any_frontmatter_gets_an_answer(value: str, tag: str) -> None:
    text = f"---\nname: other\nx: {tag}{value}\n---\n"
    with TemporaryDirectory() as folder:
        found = answer(Path(folder).resolve(), agent(text))

    assert isinstance(found, Agent | Refused)


SPELLINGS = {
    "BOM": "\ufeff" + OURS,
    "CRLF": OURS.replace("\n", "\r\n"),
    "blank lines first": "\n \u00a0\n" + OURS,
    "spaces around a fence": OURS.replace("\n---\n", "\n ---  \n"),
    "a fence after the end": OURS.replace("\n---\n", "\n ---\nx: y\n---\n"),
    "escapes": OURS.replace("name", '"n\\u0061me"'),
    "merge": f"---\nx: &x {{name: {LEAD}, y: 1}}\n<<: *x\ny: 2\n---\n",
    "merge in a merge": (
        f"---\na: &a {{name: {LEAD}, k: 1}}\nb: &b {{<<: *a, k: 2}}\n<<: *b\n---\n"
    ),
    "not for a lead": OURS.replace("description", "mainAgent: false\ndescription"),
}


@pytest.mark.parametrize("text", SPELLINGS.values(), ids=SPELLINGS.keys())
def test_our_name_is_seen_in_any_spelling(tmp_path: Path, text: str) -> None:
    assert "defines an agent" in reason(answer(tmp_path, agent(text)))


@pytest.mark.parametrize(
    "text", ["# Notes\n", "# Notes\n---\nname: [\n---\n", "", "---\n# none\n---\n"]
)
def test_a_file_that_names_no_agent_passes(tmp_path: Path, text: str) -> None:
    assert answer(tmp_path, agent(text)) == Agent(LEAD)


@pytest.mark.parametrize(
    "manifest",
    [
        '{"Entries": [{"PATH": "t"}]}',
        '{"entries": [{"path": "t"}]}'.replace("s", "\u017f"),
        '{"entries": [{"path": "t"}]}'.replace("s", "\\u017f"),
        '{"INHERITS": [{"path": "m.json"}]}',
        '{"inherit\u017f": [{"path": "m.json"}]}',
    ],
)
def test_a_key_counts_in_any_case(tmp_path: Path, manifest: str) -> None:
    files: Files = {AGENTS: manifest, "m.json": entries("t"), "t/x.md": OURS}

    assert "t/x.md defines" in reason(answer(tmp_path, files))


def test_the_personal_folder_s_key_counts_in_any_case(tmp_path: Path) -> None:
    files: Files = {
        PERSONAL: '{"per\u017fonal_customization_DIR": "p"}',
        "p/.agents/agents/x.md": OURS,
    }

    assert "x.md defines" in reason(answer(tmp_path, files))


# ---- Links -------------------------------------------------------------------


@pytest.mark.parametrize(
    ("link", "file"),
    [
        (".agents", "agents/x.md"),
        (".agents/agents", "x.md"),
        (".agents/agents/x", "agent.md"),
        (".agents/agents/x.md", ""),
        (".agents/plugins/p", "agents/x.md"),
    ],
)
@pytest.mark.parametrize("target", ["project/t", "out"])
def test_a_link_is_followed(tmp_path: Path, link: str, file: str, target: str) -> None:
    where = places(tmp_path)
    write(tmp_path, {f"{target}/{file}".rstrip("/"): OURS})
    linked = tmp_path / "project" / link
    linked.parent.mkdir(parents=True, exist_ok=True)
    linked.symlink_to(tmp_path / target)

    assert "defines an agent" in reason(checked_agent(LEAD, where, []))


@pytest.mark.parametrize(
    ("link", "target"),
    [
        (".agents/agents/x.md", "nowhere"),
        (".agents/agents", "agents"),
        (AGENTS, "nowhere"),
        (PERSONAL, "nowhere"),
    ],
)
def test_a_link_that_leads_nowhere_is_refused(
    tmp_path: Path, link: str, target: str
) -> None:
    where = places(tmp_path)
    linked = tmp_path / "project" / link
    linked.parent.mkdir(parents=True)
    linked.symlink_to(target)
    (linked.parent / "q").mkdir()

    assert "cannot be checked" in reason(checked_agent(LEAD, where, []))


def test_manifests_that_inherit_each_other_end(tmp_path: Path) -> None:
    files: Files = {AGENTS: inherits("m.json"), "m.json": inherits(AGENTS)}

    assert answer(tmp_path, files) == Agent(LEAD)


def test_links_that_make_an_endless_tree_are_refused(tmp_path: Path) -> None:
    where = places(tmp_path)
    plugins = tmp_path / "project" / ".agents" / "plugins"
    plugins.mkdir(parents=True)
    for name in ("p", "q"):
        (plugins / name).symlink_to("..")

    assert "too many folders" in reason(checked_agent(LEAD, where, []))


def test_a_pipe_is_refused(tmp_path: Path) -> None:
    where = places(tmp_path)
    folder = tmp_path / "project" / ".agents" / "agents"
    folder.mkdir(parents=True)
    os.mkfifo(folder / "x.md")

    assert "it is no file" in reason(checked_agent(LEAD, where, []))


# ---- The arguments -----------------------------------------------------------


@pytest.mark.parametrize("spelling", ["-agent=x", "--agent=x", "-agent x", "--agent x"])
def test_the_agent_asked_for_runs(tmp_path: Path, spelling: str) -> None:
    asked = ["-p", "GO", *spelling.split(" ")]

    assert answer(tmp_path, {}, *asked) == Agent(AgentName("x"))


def test_both_the_agent_asked_for_and_our_lead_are_checked(tmp_path: Path) -> None:
    told = [
        reason(answer(tmp_path, agent(text), "--agent", "other"))
        for text in (OURS, OTHER)
    ]

    assert [LEAD in told[0], "named other" in told[1]] == [True, True]


@pytest.mark.parametrize(
    ("arguments", "why"),
    [
        (["--agent"], "--agent needs"),
        (["--agent="], "--agent needs"),
        (["--agent", ""], "--agent needs"),
        # A shell's $() would cut the line's end off the checked name.
        (["--agent", "x\n"], "--agent needs"),
        (["--agent", "x", "-agent=x"], "only once"),
        (["--add-dir"], "--add-dir needs"),
        (["--settings", "{}"], "--settings is set by"),
        (["-settings={\n}"], "--settings is set by"),
        (["-p", "GO", "--gemini_dir=/x"], "--gemini_dir is set by"),
        (["--app_data_dir", "../x"], "--app_data_dir is set by"),
        (["-log-file", "/x"], "--log-file is set by"),
        (["--", "--settings", "{}"], "--settings is set by"),
    ],
)
def test_bad_arguments_are_told(tmp_path: Path, arguments: list[str], why: str) -> None:
    given_back = answer(tmp_path, {}, *arguments)

    assert isinstance(given_back, BadArguments)
    assert why in given_back.reason


@pytest.mark.parametrize("argument", ["--agents", "agent", "---agent=x", "--Agent=x"])
def test_what_only_looks_like_a_flag_is_left_to_agy(
    tmp_path: Path, argument: str
) -> None:
    assert answer(tmp_path, {}, argument) == Agent(LEAD)


ADDED: list[Callable[[Path], str]] = [
    lambda base: str(base / "o"),
    lambda _: "../o",
    lambda _: "~/../o",
    lambda base: (base / "o").as_uri(),
    lambda base: f"file://localhost{base}/o",
    lambda base: str(base / "o" / "sub"),
]


@pytest.mark.parametrize("spelling", ADDED)
@pytest.mark.parametrize("flag", ["--add-dir {}", "-add-dir={}"])
def test_an_added_folder_is_checked_up_to_its_root(
    tmp_path: Path, spelling: Callable[[Path], str], flag: str
) -> None:
    write(tmp_path / "o", {".git/HEAD": "", "sub/k": "", ".agents/agents/x.md": OURS})

    told = reason(answer(tmp_path, {}, *flag.format(spelling(tmp_path)).split(" ")))

    assert told.startswith(f"{tmp_path}/o/.agents/agents/x.md defines")


def test_an_added_folder_s_personal_folder_is_checked(tmp_path: Path) -> None:
    files: Files = {
        f"../o/{PERSONAL}": '{"personal_customization_dir": "people/{user}"}',
        "../o/people/ann/.agents/agents/x.md": OURS,
    }

    told = reason(answer(tmp_path, files, "--add-dir", "../o"))

    assert "o/people/ann/.agents/agents/x.md defines" in told


@pytest.mark.parametrize("folder", ["nowhere", "file:nowhere", "file.txt"])
def test_an_added_folder_that_is_none_is_refused(tmp_path: Path, folder: str) -> None:
    files: Files = {"file.txt": ""}

    assert "cannot be checked" in reason(answer(tmp_path, files, "--add-dir", folder))


# ---- The command -------------------------------------------------------------


@pytest.mark.parametrize(
    ("arguments", "code", "out", "err"),
    [
        (["-p", "GO"], 0, f"{LEAD}\n", ""),
        (["--agent", "other"], 1, "", "defines an agent named other"),
        (["--agent="], 2, "", "--agent needs"),
    ],
)
def test_the_command_says_which_agent_to_run(  # noqa: PLR0913
    tmp_path: Path,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
    arguments: list[str],
    code: int,
    out: str,
    err: str,
) -> None:
    where = places(tmp_path)
    write(where.home, {"p/ann/.agents/agents/x.md": OTHER})
    write(where.cwd, {PERSONAL: '{"personal_customization_dir": "~/p/{user}"}'})
    monkeypatch.chdir(where.cwd)
    monkeypatch.setenv("HOME", str(where.home))
    monkeypatch.setenv("USER", "ann")

    done = main(["--lead", LEAD, "--state", str(where.state), "--", *arguments])

    printed = capsys.readouterr()
    assert (done, printed.out) == (code, out)
    assert err in printed.err


def test_without_a_user_variable_the_account_s_name_counts(
    monkeypatch: pytest.MonkeyPatch, tmp_path: Path
) -> None:
    monkeypatch.delenv("USER", raising=False)

    assert places_here(tmp_path).user == pwd.getpwuid(os.getuid()).pw_name


@pytest.mark.parametrize(
    ("folder", "code", "err"),
    [("people", 0, ""), ("people/{user}", 1, "people/{user} needs USER")],
)
def test_a_user_with_no_name_is_refused_only_where_it_counts(  # noqa: PLR0913
    tmp_path: Path,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
    folder: str,
    code: int,
    err: str,
) -> None:
    def no_account(uid: int) -> pwd.struct_passwd:
        raise KeyError(uid)

    where = places(tmp_path)
    write(where.cwd, {PERSONAL: json.dumps({"personal_customization_dir": folder})})
    monkeypatch.chdir(where.cwd)
    monkeypatch.delenv("USER", raising=False)
    monkeypatch.setattr(pwd, "getpwuid", no_account)

    done = main(["--lead", LEAD, "--state", str(where.state), "--"])

    assert done == code
    assert err in capsys.readouterr().err


@pytest.mark.parametrize(
    "arguments", [[], ["--lead", LEAD, "--"], ["--lead", LEAD, "--state", "s", "-p"]]
)
def test_the_command_refuses_a_call_it_does_not_know(
    capsys: pytest.CaptureFixture[str], arguments: list[str]
) -> None:
    assert main(arguments) == 2

    assert "usage: " in capsys.readouterr().err


def test_the_program_exits_with_the_answer(tmp_path: Path) -> None:
    program = Path(__file__).with_name("agent_names.py")
    hooks = Path(agy_project.__file__).parent

    done = subprocess.run(
        [sys.executable, program, "--lead", LEAD],
        cwd=tmp_path,
        env={"PYTHONPATH": str(hooks)},
        capture_output=True,
        text=True,
        check=False,
    )

    assert (done.returncode, done.stdout) == (2, "")
    assert done.stderr.startswith("usage: ")
