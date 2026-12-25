# Handover

Read this before you hand over, or when the hub was ended by mistake.

## Hand over

1. Let the helpers at work hand back.
2. Run it. `<where it stands>` names what you handled: the runs you revived, the
   agents you told, and the deploy or restart it was for. So your successor does
   not do it twice or hand over again.

   ```bash
   state handover --reason context --summary "<where it stands>" --next "<step>"
   ```

   Use `context` also when the user asks or the setup changed: `--reason user`
   starts no successor. The lead rule "never `context` before the guard's
   warning" does not hold for chief: the user set its limit.
3. The first run is refused with the index your successor loads. Promote what it
   must read and demote what is stale: `state retier <seq> --tier <t>`. A done
   goal gets `--tier archive`. Then run the refusal's fix line.
4. Run the launch line it ends with as your last act. The successor starts by
   itself and this session ends.

No launch line, or one refused at the cap on relays: no successor starts. Tell
the user to open a new session in this folder with `/chief resume <run>`. Do
nothing more.

## Undo a mistaken end

`<run>` is the id `state init` printed. The query lists the lines, newest first.
Void only the highest seq of each type, in the order below. A `fleet/notes.done`
below the top `fleet.enough` is from an earlier undo: leave it.

```bash
state sql "SELECT seq, type FROM events WHERE run_id = '<run>' AND type IN ('fleet.enough', 'fleet/notes.done') ORDER BY seq DESC"
state void <seq of fleet/notes.done> "ended in error"
state void <seq of fleet.enough> "ended in error"
```
