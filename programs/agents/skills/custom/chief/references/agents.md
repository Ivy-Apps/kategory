# Agents

Read this when a message does not arrive or an agent must stop. Read it too when
a restart or a reboot cut sessions, or many are gone at once.

## A message that does not arrive

- `chief tell` exits 2 once: run it again. A session just launched or handing over
  looks like a gone one. Twice: `SKILL.md`, Reaching an owner, says what to do.
  An answer stored before needs no new message after a revive.
- It exits 1: where the agent takes messages is not known. Run it once more, then
  show the user. Never revive on "cannot tell".
- SendMessage: `to` is the whole address, `uds:...`. A stale socket: run the
  command again for the new address.
- `success` means queued, not read: a dialog there may hold it. The item comes
  back: tell it once more. Back again: show the user, then `chief seen <handle>`.
- Never revive a run whose session lives: two sessions on one run is worse.
- An `unmoved` row of `chief open`: the answer is stored, and its agent logged no
  work since. Leave it: the watch prints it when it is time to tell the agent.

## Stopping an agent

The 6 h item, or a refused `chief archive <run>`, prints the only grounds to stop
one that still goes on. It prints the text to send too.

- Never stop one that waits for the user.
- No progress for 6 h since your message: the user set this rule, so ask nobody.
  Count from the time `chief acts` shows, not from the item. `SKILL.md`, Quiet,
  says what to do before that.
- The agent stops itself and shows up as stopped: archive it, unless its PR is open
  (`pull-requests.md`, Archive), and tell the user.
  It does not stop: show the user, with its session's name.

## Dead runs

`chief archive --dead` closes only runs whose session is gone and that were quiet
for 24 h. It deletes nothing.

- Tell the user each question, unused answer, open PR and unsaved work it names.
- Do no more for a closed run unless the user wants its work. Its PR's item:
  show the user, then `chief seen <handle>`.
- Exit 2 closed nothing, exit 1 not all: tell the user why. Cut short: run it
  again for the rest.
- `chief start revive <run>` brings back a run chief closed, with its questions
  open again. Never revive a run the user stopped.

## After a restart or a reboot

No item reports one. You learn it from the user, from your folder's
instructions, or from many gone sessions at once. No time known: take the runs of
the gone items.

1. Find the runs it cut, as `state.md` says. A run that `chief acts` shows as
   revived since needs only step 4.
2. Run `chief sessions alive <session>` twice for each. Only exit 1 both times is
   dead.
3. Revive each dead one once with `chief start revive <run>`. You launched it: do
   it now. Others need the user's word. The user's order to restart is that word
   for the runs it cut.
4. Tell each revived agent, and each live one the restart touched:

   ```text
   <There was a deploy and the servers restarted, or: the machine rebooted>. Your subagents may have stopped. Check whether each still runs, and start again what is missing. Then state next.
   ```

5. Tell the user in one line which agents go on and which wait for their word.
6. The setup changed too: hand over now, as the last act (`handover.md`).
