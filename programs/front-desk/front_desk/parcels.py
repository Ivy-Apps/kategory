"""The staff pages for parcels and shelves."""

from front_desk import store
from front_desk.http import Request, Response, staff

SORTS = {"arrived": "arrived_at", "recipient": "recipient"}


@staff
def list_parcels(req: Request) -> Response:
    order = SORTS[req.query.get("sort", "arrived")]
    shelf = req.query.get("shelf")
    found = req.conn.execute(
        "SELECT id, recipient, shelf, arrived_at FROM parcels"
        + " WHERE status = 'waiting' AND (? IS NULL OR shelf = ?)"
        + f" ORDER BY {order}, id",
        (shelf, shelf),
    )
    return Response(200, store.rows(found))


@staff
def list_shelves(req: Request) -> Response:
    found = req.conn.execute("SELECT name, free FROM shelves ORDER BY name")
    return Response(200, store.rows(found))


@staff
def move_parcel(req: Request) -> Response:
    parcel_id = int(str(req.body["id"]))
    shelf = str(req.body["shelf"])
    if not store.take_slot(req.conn, shelf):
        return Response(409, "no free slot")
    left = store.place(req.conn, parcel_id, shelf)
    if left is None:
        return Response(404)
    store.give_slot(req.conn, left)
    return Response(204)


def list_recipients(req: Request) -> Response:
    found = req.conn.execute(
        "SELECT DISTINCT recipient, phone, address FROM parcels ORDER BY recipient"
    )
    return Response(200, store.rows(found))
