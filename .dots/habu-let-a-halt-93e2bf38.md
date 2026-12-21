---
title: "Let a halt end a served session's outstanding request"
status: open
priority: 2
issue-type: task
created-at: "2026-12-21T08:58:46.830511+01:00"
---

Problem: in src/lib/db.f a served session's PIN, FETCH and COMMIT go through ASKED, which defers halts (db.f ~:928-939: 'one that does not serves none'), and DB:DETACH's AWAIT-READER waits for the server's end of stream with no deadline even during a halt's unwind (TASK:HALT-UNWIND is a no-op once TCB.STOP is set). So a client whose server stalls after WELCOME cannot be stopped: Maki's service stop waits until systemd's TimeoutStopSec kills it (Maki review rvhaslock M1, 2026-12-21; reproducer: Maki test/service.f's held-turn stand-in holding a PIN (kind 4) in place of the TURN). Acceptance: a halt of a task waiting on a served request or on DETACH's end ends within a stated bound with the session marked lost and its socket closed (no wait on the server), the state change modelled in spec/DbServe.tla and TLC-checked through norbert; the reproducer's stop bounded. Depends: none. Claim: tim (design first).
