"""Small Python programs as hooks: the tests of the hook contract and of each
backend's adapter declare and run them."""

import sys

from agent_hook import Json, JsonObject

# Appends the event a hook reads, as one line, to the file its argument names.
RECORD = "import sys; open(sys.argv[1], 'a').write(sys.stdin.read() + '\\n')"


def declared(name: str, tools: list[Json] | None, code: str) -> JsonObject:
    """A manifest's entry for the hook that runs `code`."""
    return {"name": name, "tools": tools, "command": [sys.executable, "-c", code]}
