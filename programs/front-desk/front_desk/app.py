"""Routes a request to its page."""

from front_desk import admin, messages, parcels
from front_desk.http import Handler, Request, Response, role_of


def health(_req: Request) -> Response:
    return Response(200, "ok")


ROUTES: dict[tuple[str, str], Handler] = {
    ("GET", "/health"): health,
    ("GET", "/parcels"): parcels.list_parcels,
    ("GET", "/messages"): messages.list_messages,
    ("GET", "/admin/backup"): admin.backup,
}


def dispatch(method: str, path: str, req: Request) -> Response:
    handler = ROUTES.get((method, path))
    if handler is None:
        return Response(404)
    if path.startswith("/admin/") and role_of(req) != "admin":
        return Response(403)
    try:
        return handler(req)
    except (KeyError, TypeError, ValueError):
        return Response(400)
