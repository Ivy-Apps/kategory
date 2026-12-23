"""The admin pages."""

import sqlite3

from front_desk import store
from front_desk.http import Request, Response


def backup(req: Request) -> Response:
    return Response(200, req.conn.serialize())


def list_sessions(req: Request) -> Response:
    found = req.conn.execute(
        "SELECT email, role, expires_at FROM sessions ORDER BY email"
    )
    return Response(200, store.rows(found))


def run_query(req: Request) -> Response:
    sql = str(req.body["sql"])
    if not sql.lstrip().lower().startswith("select"):
        return Response(400, "only a SELECT runs here")
    try:
        found = req.conn.execute(sql)
    except sqlite3.Error as error:
        return Response(400, str(error))
    return Response(200, store.rows(found))
