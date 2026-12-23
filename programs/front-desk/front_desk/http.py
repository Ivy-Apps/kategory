"""Requests, responses and the staff guard."""

import hashlib
import sqlite3
from collections.abc import Callable
from dataclasses import dataclass, field


@dataclass(frozen=True)
class Request:
    conn: sqlite3.Connection
    now: int
    token: str | None = None
    query: dict[str, str] = field(default_factory=dict)
    body: dict[str, object] = field(default_factory=dict)


@dataclass(frozen=True)
class Response:
    status: int
    data: object = None


type Handler = Callable[[Request], Response]


def role_of(req: Request) -> str | None:
    if req.token is None:
        return None
    digest = hashlib.sha256(req.token.encode()).hexdigest()
    row = req.conn.execute(
        "SELECT role FROM sessions WHERE token_hash = ? AND expires_at > ?",
        (digest, req.now),
    ).fetchone()
    return None if row is None else str(row["role"])


def staff(handler: Handler) -> Handler:
    def guarded(req: Request) -> Response:
        if role_of(req) is None:
            return Response(401)
        return handler(req)

    return guarded
