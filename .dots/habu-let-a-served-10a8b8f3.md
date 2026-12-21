---
title: "Let a served client see a writer failure's end only after the session is releasing"
status: open
priority: 2
issue-type: task
created-at: "2026-12-21T02:58:25.478145+01:00"
---

Problem (norbert's TLC review of the lock races, 2026-12-21, F2): WRITER-FAIL (src/lib/db.f) shuts the socket down both ways while the session still holds its store's flock, before RELEASE's RELEASING+, so a client's follow-up right after a writer failure can be refused busy by that session (DbStoreLock's NoSelfBusy fails at level 15 with the failure modelled); the same race L2 closed for a REFUSED. Acceptance: the client sees the end only after RELEASING+ (WRITER-FAIL's shutdown moved, or RELEASE's order taking it), modelled in spec/DbStoreLock.tla (the writer's failure an action, NoSelfBusy covering it) and in spec/DbServe.tla where it models the writer's stop, both TLC-checked through norbert; a test where it can be made deterministic. Depends: the lock races' landing (change usurzokoxlwr). Claim: tim.
