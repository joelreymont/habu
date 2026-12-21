---
title: "Check HttpServe's properties against mutants"
status: open
priority: 2
issue-type: task
created-at: "2026-12-21T01:41:10.621008+01:00"
---

Problem: HttpServe's README mutants are prose edits with no cfg (ClosedOnce, JoinFree, NoAcceptAfterStop, NoLostWake, EndedReaped, and since HTTP:BIND BoundHeld and PortKept), and TypeOK, StopIdle, Lists, PassedOpen, KillCount, SocketClosed, StopEnds, StartWorks, UnixWithTcp and UnixServed have no mutant at all, so TLC never confirms that each property can fail (norbert's HttpServe bind review, 2026-12-21). Acceptance: a Mutant constant with gated cfgs, as Db and ModelCall have, so TLC checks each mutant fails its property at the level the explorer found; every property has one. Depends: none. Claim: unassigned.
