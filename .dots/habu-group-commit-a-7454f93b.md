---
title: "Group commit: a write gives the turn back before its syncs"
status: open
priority: 2
issue-type: task
created-at: "2026-12-21T22:22:15.068024+01:00"
---

Problem: a Zen write holds the in-process turn and the writer flock through its commit's syncs (~9 ms of every committing turn; ~100 commits/s cap; a 10,000-record put held 2.6-2.8 s and a probe put during it waited 2,757 ms) (carl, measured: /tmp/carl-whold/table.txt). Requirement (Zen AGENTS.md:58-59, Joel 2026-11-30: "it's important that we are highly concurrent so that many users can work with the system at the same time!"). Design H1 in /tmp/carl-wcdz/design.md (Fable): a managed write appends and gives the turn back before any sync; one leaving writer syncs once and publishes the newest applied root for every writer it covers; WRITE returns once durable; an FSM:DEFINE machine with a spec beside DbTurn.tla, applied and durable roots in Db.tla; write path and commit are LEAN GENERATED (lean-habu first). Acceptance: a write's wait no longer includes other writes' syncs, measured on carl's workload; spec passes TLC. Depends: habu-drop-db-s-bf38ddb0, habu-name-each-db-2039453b (same Lean words, in order). Claim: jerry.
