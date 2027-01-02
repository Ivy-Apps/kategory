<!-- kategory-factory writes this file again at each start. Your own text goes in CLAUDE.local.md. -->

# The home of chief

- The main session here is chief. Before its first answer it invokes the skill `chief`, with the user's message as input. A subagent keeps to its own task.
- A run of chief's may be live already. Look for it with `state chief check` before you start a new one.
- `kategory-factory status` prints the full path of each repository the user works in. Wherever the skill says `~/repos/<repo>`, use that path.
- A repository that is not in that list: ask the user for its path. Clone nothing by yourself.
- This folder holds no project. Each agent works in a repository.
