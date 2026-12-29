# Roadmap

A roadmap is an ordered list of items for chief, stored by `state roadmap`.
Sections 1 to 4 use the picks of the talk: each names its pick and says only
what differs. Sections 5, 6 and Later edits are plain commands you run at the
pick, with no pick of their own.

## 1. List first

Pick `discuss`. Agree on the list with the user before you design anything.
Fill in what is known: section 3 settles Role, After and Until.

Keep it in the run's `notes.md`, then register that file. Register it again
each time it changes, so a successor finds the list:

```markdown
## Roadmap

Re-read references/roadmap.md before you go on.

| Item | Issues | Role | After | Until |
|---|---|---|---|---|
| handover | <url>, or to design | 10x-engineer | architecture | merged |
```

Once the items are added, `state roadmap` is the only truth.

## 2. Design each issue

Pick `finalize`, once per issue. Deliver it as an issue: on a roadmap that is
settled, so skip Deliver's ask. An issue that exists may skip `finalize`. Read
it: it must hold Decisions and acceptance criteria, and no open question. The
user must confirm it is the design. Then link it as it is. Else `finalize` it.

## 3. Group issues into items

Pick `discuss` when the grouping is not obvious.

- An item is one PR to main of its repository. It covers one or more issues.
- Its role is `engineer`, or `10x-engineer` for work to break into tasks.
- `--after` names the items it needs.
- `--until live` is for an item that ends in a deploy. What comes after it
  waits until it is live, not only merged. It has a PR too, usually the
  version bump in the host's repository.
- An item may have no issue, such as a deploy: its prompt holds the task.

## 4. One prompt per item

Pick `prompt`, once per item. Answer `give`, never `spawn`: chief starts it.

1. Write it as the **Roadmap item** entry of `deliver.md`'s Prompt says.
2. Register it: `state artifact <path> --kind brief --tier core`. It prints
   `artifact <run>:<seq>`. That is the ref `--brief` takes.
3. Record `brief.written`, or `10x/brief.written` for a 10x, as the skill's
   Prompt says. This moves the talk on. It gives no ref.

A prompt does not end your turn. Do not print it. Go on to the next item.

## 5. Add the items

Add in order of need: `--after` takes only items already on this run's roadmap.

```bash
state roadmap add handover \
  --issue <url> \
  --brief <run>:<seq> \
  --role 10x-engineer \
  --after architecture
```

`--issue` repeats, once per issue. `--after` takes several items with commas.

## 6. Show it

Run `state roadmap`, then send the message below. It ends your turn, not the
talk: record no `enough` until the user is done. The message holds:

- the list it prints;
- each prompt's path;
- how to hand it on: "tell chief to take run `<run>`". `<run>` is the part of
  a ref before the colon;
- each need on an item of another roadmap, such as "`handover` comes after
  `login` of run `<other run>`". Chief sets that link right after the take,
  before it starts anything.

## Later edits

- **Change:** `state roadmap change <item>` with the flags of `add`.
- **New prompt text:** a ref is a snapshot. Register the edited file again,
  then `state roadmap change <item> --brief <new ref>`.
- **Order:** `state roadmap change <item> --first` moves it to the front.
  `--after none` clears its needs.
- **Remove:** `state roadmap drop <item>`.
- **New issue text:** edit the issue. The roadmap needs no change, so a take
  prints nothing. After a take, the user tells chief which item's issue changed.
- **After a take:** make the same edits here. Then the user tells chief to
  take the run again, and names each changed item. The take adds new items but
  only prints a difference. Chief applies it once the user names the item.
- **After `enough`:** the run takes no edits. Start a new architect run.
