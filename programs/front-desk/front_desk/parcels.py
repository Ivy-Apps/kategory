"""The staff pages for parcels."""

from front_desk import store
from front_desk.http import Request, Response, staff


@staff
def list_parcels(req: Request) -> Response:
    found = req.conn.execute(
        "SELECT id, recipient, shelf, arrived_at FROM parcels"
        + " WHERE status = 'waiting' ORDER BY arrived_at"
    )
    return Response(200, store.rows(found))
