"""The nightly run: returns, reminders and old sessions."""

import sqlite3
from typing import Protocol

DAY = 86_400
HOLD_DAYS = 14
REMIND_DAYS = 3
ATTEMPTS = 3


class SmsError(Exception):
    """The provider did not take the message."""


class Sms(Protocol):
    def send(self, phone: str, text: str) -> None: ...


def run(conn: sqlite3.Connection, sms: Sms, now: int) -> list[int]:
    """Does the night's work and returns the parcels whose reminder failed."""
    return_to_sender(conn, now)
    forget_sessions(conn, now)
    due = conn.execute(
        "SELECT id, phone, shelf FROM parcels WHERE status = 'waiting'"
        + " AND reminded_at IS NULL AND arrived_at <= ?",
        (now - REMIND_DAYS * DAY,),
    ).fetchall()
    return [
        row["id"]
        for row in due
        if not remind(conn, sms, row["id"], row["phone"], row["shelf"], now)
    ]


def return_to_sender(conn: sqlite3.Connection, now: int) -> None:
    waiting = conn.execute(
        "SELECT id, shelf, arrived_at FROM parcels WHERE status = 'waiting'"
    ).fetchall()
    with conn:
        for row in waiting:
            if now - row["arrived_at"] < HOLD_DAYS * DAY:
                _ = conn.execute(
                    "UPDATE parcels SET status = 'returned' WHERE id = ?", (row["id"],)
                )
                _ = conn.execute(
                    "UPDATE shelves SET free = free + 1 WHERE name = ?", (row["shelf"],)
                )


def remind(
    conn: sqlite3.Connection, sms: Sms, parcel_id: int, phone: str, shelf: str, now: int
) -> bool:
    for _attempt in range(ATTEMPTS):
        try:
            sms.send(phone, f"Your parcel waits on shelf {shelf}.")
            with conn:
                _ = conn.execute(
                    "UPDATE parcels SET reminded_at = ? WHERE id = ?", (now, parcel_id)
                )
        except (SmsError, sqlite3.OperationalError):
            continue
        return True
    return False


def forget_sessions(conn: sqlite3.Connection, now: int) -> None:
    with conn:
        _ = conn.execute("DELETE FROM sessions WHERE expires_at < ?", (now,))
