# Agents

Read this when a message does not arrive or an agent must stop. Read it too when
a restart or a reboot cut sessions, or many are gone at once.

## A message that does not arrive

- `chief tell` exits 2: the session is gone. Run it once more first: a session
  just launched or handing over looks the same. Gone twice: its `fix:` line
  brings the run back or says who may. An answer stored before needs no new
  message after a revive.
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

Stop one that still goes on only when:

- the user's words cancel or move its work
- another agent has the work
- it is still quiet at the 6 h item, after your message. The user set this rule,
  so ask nobody. No message sent yet: send that one first.

Send the text the item prints, or a refused `chief archive <run>`. The agent
stops itself and shows up as stopped: archive it and tell the user. It does not
stop: show the user, with its session's name. Never stop one that waits for the
user.

## Dead runs

`chief archive --dead` closes only runs whose session is gone and that were quiet
for 24 h. It deletes nothing.

- Tell the user each question, unused answer, open PR and unsaved work it names.
- Note each closed run with the codes of its questions, topic `closed-runs`, tier
  `core`: `chief open` lists neither. A revive opens its questions again.
- Do no more for a closed run unless the user wants its work. Its PR's item:
  show the user, then `chief seen <handle>`.
- Exit 2 closed nothing, exit 1 not all: tell the user why. Cut short: run it
  again for the rest.
- `chief start revive <run>` brings back a run chief closed. Never revive a run
  the user stopped.

## After a restart or a reboot

No item reports one. You learn it from the user, from your folder's
instructions, or from many gone sessions at once. They give its time too.

1. Find the runs it cut, as `state.md` says. Leave out a run that `chief acts`
   shows as revived since.
2. Run `chief sessions alive <session>` twice for each. Only exit 1 both times is
   dead. Exit 2 is "cannot tell".
3. Revive each dead one once with `chief start revive <run>`. You launched it: do
   it now. Others need the user's word. The user's order to restart is that word
   for the runs it cut.
4. Tell each revived agent, and each live one the restart touched:

   ```text
   <There was a deploy and the servers restarted, or: the machine rebooted>. Your subagents may have stopped. Check whether each still runs, and start again what is missing. Then state next.
   ```

5. Tell the user in one line which agents go on and which wait for their word.
6. The setup changed too: hand over now, as the last act (`handover.md`).
