# Front desk

The parcel desk of an office building, as a small HTTP service on SQLite.

- Staff sign in with a bearer token. Every staff member works on every parcel.
- Admins run the `/admin` pages too. They can download the whole database.
- A parcel waits on a shelf for 14 days. After that it goes back to its sender.
- A shelf has a fixed number of slots. `free` counts the empty ones.
- Residents leave messages for the desk. They have no login.

Run the tests with `python -m pytest tests` in this folder.
