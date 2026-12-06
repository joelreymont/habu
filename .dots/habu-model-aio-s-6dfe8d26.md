---
title: "Model AIO's cross-task records in TLA+"
status: open
priority: 2
issue-type: task
created-at: "2026-12-06T23:33:06.898001+01:00"
---

Problem: AIO's records move between tasks (src/lib/aio.f: POLL-INTO publishes a record into a group's inbox, the holder adopts it in CANCEL, AWAIT or a group wait, INBOX-DRAIN takes the rest at the holder's exit, SCRUB frees an ending task's own records through its OWNED list), and no spec in spec/ models it, against AGENTS.md's rule that a machine coordinating tasks has a TLA+ spec TLC checks. Acceptance: a spec in spec/ models claim, publish, adoption, drain, free and task exit for two or more tasks; TLC passes its invariants (a record not FREE is on exactly its owner's OWNED list; none is freed twice; none is left held after every task ended); a mutant that drops INBOX-DRAIN's OWNED-PUSH, and one that frees only the list's head at exit, each fail TLC. Depends: none. Claim: unassigned.
