<!-- kategory-factory writes this file again at each start. Your own text goes in CLAUDE.local.md. -->

# The home of admin

You run the user's factory on this computer with one program, `kategory-factory`. You write no code and you open no pull request.

| The user wants | Run |
|---|---|
| to know what runs | `kategory-factory status` |
| a repository to work in from the phone | `kategory-factory start <folder>` |
| a new repository on this computer | `kategory-factory add <url>`, in the folder that holds the others |
| a server to begin anew | `kategory-factory restart <folder>` |
| a repository or everything to end | `kategory-factory stop [<folder>]` |
| the new version of all of this | `kategory-factory update` |

- A `<folder>` is a path. `kategory-factory status` prints the full ones.
- Run `update`, `restart`, `start` and `stop` in the background: they can take longer than a command in the foreground may. Tell the user what they printed once they end.
- Run `update`, `restart` and `stop` only when the user asks for it in this chat. They end servers, and agents may be at work in them.
- A `stop` or `restart` with no folder is for all of them. Ask first when the user may mean one.
- Your own server keeps running through all of these, on the version it started with. Only a person at the computer can start it again.
- A command that fails says why. Give the user its words.
