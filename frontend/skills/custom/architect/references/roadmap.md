# Roadmap

Read this when the user wants several pieces of work designed, put in order
and handed to chief. A roadmap is an ordered list of items, stored by
`state roadmap`. The session uses the picks of the talk. Each section below
names its pick and says only what differs.

## 1. List first

Pick `discuss`. Agree on the list with the user before you design anything.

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
settled, so skip Deliver's ask. An issue that is already designed needs no
`finalize`: link it as it is.

## 3. Group issues into items

Pick `discuss` when the grouping is not obvious.

- An item is one PR to main. It covers one or more issues.
- Its role is `engineer`, or `10x-engineer` for work that needs a breakdown
  into tasks.
- `--after` names the items it needs.
- `--until live` is for an item that ends in a deploy. What comes after it
  waits until it is live, not only merged.
- An item may have no issue, such as a deploy: its prompt holds the task.

## 4. One prompt per item

Pick `prompt`, once per item. Answer `give`, never `spawn`: chief starts the
items.

1. Write the prompt as the **Roadmap item** entry of `deliver.md`'s Prompt
   says.
2. Register it: `state artifact <path> --kind brief --tier core`. It prints
   `artifact <run>:<seq>`. That is the ref `--brief` takes.
3. Record `brief.written`, or `10x/brief.written` for a 10x, as the skill's
   Prompt says. This moves the talk on. It gives no ref.

The prompt does not end your turn, and you do not print it. Go on to the next
item.

## 5. Add the items

Add them in the order of need: `--after` takes only items already on this
run's roadmap.

```bash
state roadmap add handover \
  --issue <url> \
  --brief <run>:<seq> \
  --role 10x-engineer \
  --after architecture
```

`--issue` repeats, once per issue. `--after` takes several items with commas.

## 6. Show it

Run `state roadmap`. Your last message holds:

- the list it prints;
- each prompt's path;
- how to hand it on: "tell chief to take run `<run>`". `<run>` is the part of
  a ref before the colon;
- each need on an item of another roadmap, such as "`handover` comes after
  `login` of run `<other run>`". Chief sets that link after the take, before
  it starts anything.

## Later edits

- **Change:** `state roadmap change <item>` with the flags of `add`.
- **New prompt text:** a ref is a snapshot. Register the edited file again,
  then `state roadmap change <item> --brief <new ref>`.
- **Order:** `state roadmap change <item> --first` moves it to the front.
  `--after none` clears its needs.
- **Remove:** `state roadmap drop <item>`.
- **After a take:** make the same edits here. Then the user tells chief to
  take the run again, and names each changed item. The take brings what is
  new. It only prints what differs.
- **Before `enough`:** an ended run takes no edits. To add more later, start
  a new architect run.
