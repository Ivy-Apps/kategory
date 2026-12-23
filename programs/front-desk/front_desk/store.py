"""The database: its schema and the queries the pages share."""

import sqlite3

SCHEMA = """
CREATE TABLE sessions (
  token_hash TEXT PRIMARY KEY,
  role TEXT NOT NULL CHECK (role IN ('staff', 'admin')),
  email TEXT NOT NULL,
  expires_at INTEGER NOT NULL
);
CREATE TABLE shelves (
  name TEXT PRIMARY KEY,
  free INTEGER NOT NULL CHECK (free >= 0)
);
CREATE TABLE parcels (
  id INTEGER PRIMARY KEY,
  recipient TEXT NOT NULL,
  phone TEXT NOT NULL,
  address TEXT NOT NULL,
  shelf TEXT NOT NULL REFERENCES shelves (name),
  arrived_at INTEGER NOT NULL,
  reminded_at INTEGER,
  status TEXT NOT NULL CHECK (status IN ('waiting', 'collected', 'returned'))
);
CREATE TABLE messages (
  id INTEGER PRIMARY KEY,
  sender TEXT NOT NULL,
  body TEXT NOT NULL
);
"""


def connect(path: str) -> sqlite3.Connection:
    conn = sqlite3.connect(path)
    conn.row_factory = sqlite3.Row
    return conn


def rows(cursor: sqlite3.Cursor) -> list[dict[str, object]]:
    return [dict(row) for row in cursor.fetchall()]


def where_ids(ids: list[int]) -> str:
    return f"WHERE id IN ({', '.join('?' for _ in ids)})" if ids else ""
