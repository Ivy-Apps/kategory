"""The admin pages."""

from front_desk.http import Request, Response


def backup(req: Request) -> Response:
    return Response(200, req.conn.serialize())
