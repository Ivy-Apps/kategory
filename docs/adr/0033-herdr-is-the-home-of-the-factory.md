# HERDR is the home of the factory, with no supervisor

## Context

`kategory-factory` turns a Mac or Linux machine into a factory the user drives
from a phone: a server per repository, one for chief and one for admin. Each
must keep running, come back after a network loss, and show the user its
errors. Something has to own these programs.

The user also opens servers and agents by hand, in the same terminal app. And
the user may reach the machine only through one of the servers that a command
is about to end.

## Decision

**The servers live in tabs of HERDR. No service of ours watches them.**

- **HERDR keeps the tabs, a loop in each tab starts its server again.** The
  factory runs, does its work and ends. It reaches HERDR by its command line,
  `$HERDR_BIN_PATH`, so it always speaks to the HERDR that runs.
- **What runs is looked up, never remembered.** A server is found by its
  program and its folder. No tab id, label or pid is stored, so a renamed tab, a
  closed one and a server opened by hand need no care. The one saved fact is
  the list of repositories that `start` opens again.
- **A folder served is one thing, and a repository is known by its git common
  directory.** Chief's and admin's homes are served folders too, always wanted
  and so never on the list. A worktree belongs to its repository.
- **Ending is asking.** SIGINT goes to the server's whole process group, then
  SIGTERM after a limit. The factory never closes a tab: one that ended well
  closes by itself, and one that failed keeps its error on the screen.
- **No command ends the server or the tabs of the folder it is called from**,
  nor an agent the user started by hand without remote control. What to end is
  a pure function of what runs and who asks, and properties hold it.
- **One command at a time**, by a lock on a file. A second one is refused.
- **Claude Code's names come in as data.** The kernel knows HERDR's command
  line, in `Processes.Factory.View.Herdr`, and no agent's.

## Consequences

- After a reboot, or after HERDR restarts, the user runs `kategory-factory
  start` again.
- Each command asks HERDR about every pane. A HERDR that gives no clear answer
  stops the command before it changes anything.
- HERDR's command line is not a promised interface. Its answers are read in one
  module, which each HERDR update checks again.
- `restart` ends only servers. An agent in a tab of its own, or in tmux, cannot
  be opened again, so it keeps running on its version, and the command says so.
- An agent the user started with remote control, and that then moved to a tab
  of its own, looks like the factory's. `stop` ends it.

## Considered options

- **A systemd or launchd service per server.** Rejected: two systems to
  support, no screen that shows a login or an error, and agents that relay into
  tabs would live somewhere else than their server.
- **A supervisor of our own.** Rejected: HERDR and a loop of a dozen lines
  already do it, and the supervisor itself would need one.
- **Close the tabs to stop.** Rejected: HERDR kills what is in a tab within a
  second, and agents lose the time to clean up.
- **Mark our tabs by label or id.** Rejected: a label can be renamed, an id is
  stale after a restart, and a server opened by hand has neither.
