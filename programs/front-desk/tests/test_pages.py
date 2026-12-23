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
