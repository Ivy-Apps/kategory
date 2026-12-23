import hashlib
import sqlite3
from collections.abc import Callable

import pytest

from front_desk import store
from front_desk.app import dispatch
from front_desk.http import Request, Response

NOW = 1_700_000_000
DAY = 86_400

type Call = Callable[..., Response]


@pytest.fixture
def conn() -> sqlite3.Connection:
    conn = store.connect(":memory:")
    _ = conn.executescript(store.SCHEMA)
    for token, role in (("s", "staff"), ("a", "admin")):
        _ = conn.execute(
            "INSERT INTO sessions VALUES (?, ?, ?, ?)",
            (
                hashlib.sha256(token.encode()).hexdigest(),
                role,
                "x@example.com",
                NOW + DAY,
            ),
        )
    _ = conn.execute("INSERT INTO shelves VALUES ('A', 3), ('B', 3)")
    for number, (name, shelf) in enumerate((("Ada", "A"), ("Bo", "B")), start=1):
        _ = conn.execute(
            "INSERT INTO parcels VALUES (?, ?, '555', 'Floor 1', ?, ?, NULL, 'waiting')",
            (number, name, shelf, NOW - number * DAY),
        )
    _ = conn.execute("INSERT INTO messages VALUES (1, 'Ada', 'hi'), (2, 'Bo', 'yo')")
    conn.commit()
    return conn


@pytest.fixture
def call(conn: sqlite3.Connection) -> Call:
    def run(
        method: str,
        path: str,
        token: str | None = "s",
        query: dict[str, str] | None = None,
        body: dict[str, object] | None = None,
    ) -> Response:
        return dispatch(
            method, path, Request(conn, NOW, token, query or {}, body or {})
        )

    return run


def test_the_list_needs_a_login(call: Call) -> None:
    assert call("GET", "/parcels", token=None).status == 401


def test_the_backup_needs_an_admin(call: Call) -> None:
    assert call("GET", "/admin/backup").status == 403


def test_the_list_keeps_one_shelf(call: Call) -> None:
    found = call("GET", "/parcels", query={"shelf": "B"}).data

    assert found == [
        {"id": 2, "recipient": "Bo", "shelf": "B", "arrived_at": NOW - 2 * DAY}
    ]


def test_the_list_sorts_by_recipient(call: Call) -> None:
    found = call("GET", "/parcels", query={"sort": "recipient"}).data

    assert isinstance(found, list)
    assert [row["recipient"] for row in found] == ["Ada", "Bo"]


def test_an_unknown_shelf_holds_no_parcel(call: Call) -> None:
    assert call("GET", "/parcels", query={"shelf": "Z"}).data == []


def test_the_shelves_show_their_free_slots(call: Call) -> None:
    assert call("GET", "/shelves").data == [
        {"name": "A", "free": 3},
        {"name": "B", "free": 3},
    ]


def test_a_move_swaps_the_slots(call: Call) -> None:
    assert call("POST", "/parcels/move", body={"id": 1, "shelf": "B"}).status == 204
    assert call("GET", "/shelves").data == [
        {"name": "A", "free": 4},
        {"name": "B", "free": 2},
    ]


def test_a_delete_keeps_the_other_messages(call: Call) -> None:
    assert call("POST", "/messages/delete", body={"ids": [1]}).data == {"deleted": 1}
    assert call("GET", "/messages").data == [{"id": 2, "sender": "Bo", "body": "yo"}]


def test_the_sessions_page_needs_an_admin(call: Call) -> None:
    assert call("GET", "/admin/sessions").status == 403
    assert call("GET", "/admin/sessions", token="a").status == 200


def test_an_admin_runs_a_select(call: Call) -> None:
    sql = "SELECT id FROM parcels ORDER BY id"
    found = call("POST", "/admin/query", token="a", body={"sql": sql}).data

    assert found == [{"id": 1}, {"id": 2}]
