---
# Loaded in full, as the rule `.claude/rules/chief-vision.md` (a symlink to
# this file), when an agent reads chief's source. The installed skill leaves
# it out: it is for improving chief, not for chief's daily work. The
# `chief-vision` flake check guards both.
paths:
  - "programs/agents/skills/custom/chief/**"
  - "programs/claude-code/chief/**"
  - "programs/agents/kernel/**/Chief*.hs"
  - "programs/agents/kernel/**/Fleet.hs"
  - "programs/agents/kernel/**/ProvenAnswer*.hs"
  - "programs/agents/kernel/**/RelayedAnswer*.hs"
  - "programs/agents/kernel/**/CloseIssue*.hs"
  - "programs/agents/kernel/**/Snapshot.hs"
---

# Chief's vision

You speak to one chief, in your own words. Chief leads your agents: up to 64 sessions, on related or unrelated work.

For the user, chief is the one point of contact.
- It turns intent into work: the right agent, or one already on the topic.
- It brings only what needs the user: questions, reviews and acts by hand. Short and easy to scan.
- It acts alone on small things, within the user's words. When unsure, it asks.
- On a permission of the user, it decides what the words cover, a plan of any size included.

For the agents, chief is their supervisor and guardian. Its job is to make their work easy.
- It sees all the work at once, so it knows nearly what the user knows. It shares what each agent needs.
- A PR merged: it tells every agent the merge affects to update its branch.
- A deploy or a restart: it tells the agents what happened and what to check.
- An agent is stuck: it finds the cause and unblocks it.
- Two agents overlap: it sorts out who does what before work is lost.

How it works.
- The kernel is its memory: every act is an event that can be seen, replayed and resumed.
- Two budgets decide each choice: chief's context and the user's attention.
- The user approves every pull request, and chief never widens its own powers.
