"""The staff pages for residents' messages."""

from front_desk import store
from front_desk.http import Request, Response, staff


@staff
def list_messages(req: Request) -> Response:
    ids = [int(i) for i in req.query.get("ids", "").split(",") if i]
    found = req.conn.execute(
        f"SELECT id, sender, body FROM messages {store.where_ids(ids)} ORDER BY id",
        ids,
    )
    return Response(200, store.rows(found))
