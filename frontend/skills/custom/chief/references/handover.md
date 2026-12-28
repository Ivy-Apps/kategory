# Handover

Read this before you hand over, or when the hub was ended by mistake.

## Hand over

1. Let the helpers at work hand back, and tell the user the result.
2. Run it, but never in a turn that asks the user something.

   ```bash
   state handover --reason context --summary '<where it stands>' --next '<step>'
   ```

   Write each `'` in either text as `'\''`. In double quotes the shell runs the
   backticks in the user's words.

   The next chief does not see this chat. `<where it stands>` holds:

   - what you handled: the runs you revived, the agents you told, and the deploy
     or restart it was for. So your successor does not do it twice or hand over
     again.
   - the user's last words, and what you last said
   - your open question with its options, and what you promised
   - each point of the user with no reply
   - any launch or merge left half done

   `--next` says to start each topic you noted for the next chief. It also names
   each half-done launch or merge to finish, and each point with no reply.

   Use `context` also when the user asks or the setup changed: `--reason user`
   starts no successor. The lead rule "never `context` before the guard's
   warning" does not hold for chief. Its limit is the `state` notice, not the
   guard's. The other two cases come at any size.
3. The first run hands nothing over. It prints a short list of what can move.
   Move a line with `state retier <seq> --tier <t>`:

   - `core`: what your successor must read. Keep a "stop acting alone" rule here.
   - `useful`: a rule or permission it does not need at once, never `archive`. It
     stays in force, as one line that loads it.
   - `archive`: a done goal, a stale note or file, and a note that the handover
     waits. With that note your successor may hand over again.

   Older items are only counted: the `... N earlier` line names the command that
   shows them. The `state record title` line is optional: it names the run.

   Then run the list's last line, the one with `--reviewed`. A long command comes
   back with `"<...>"` slots. Replace each, its double quotes too, with step 2's
   text in single quotes, as step 2 says. Give one `--next` per step.
4. Run the launch line the `--reviewed` command ends with as your last command.
   Copy it from that output: `state next` may not print it again. The successor
   starts by itself.
5. Then write your final text: a new chat, `Chief · restart N`, takes over, and
   what it starts first. Put in it too each helper's result and each reply you
   have not given yet. This session ends after it.

No launch line from the `--reviewed` command, or one refused at the cap on
relays: no successor starts. Tell the user to open a new session in this folder
with `/chief resume <run>`. Do nothing more.

## Undo a mistaken end

`<run>` is the id `state init` printed. The query lists the lines, newest first.
Void only the highest seq of each type, in the order below. A `fleet/notes.done`
below the top `fleet.enough` is from an earlier undo: leave it.

```bash
state sql "SELECT seq, type FROM events WHERE run_id = '<run>' AND type IN ('fleet.enough', 'fleet/notes.done') ORDER BY seq DESC"
state void <seq of fleet/notes.done> "ended in error"
state void <seq of fleet.enough> "ended in error"
```
