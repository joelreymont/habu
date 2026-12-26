---
title: "Emit the store's lock wait from lean-habu as db.f runs it"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-26T22:42:25.233932+01:00"
closed-at: "2026-12-26T22:47:24.895375+01:00"
---

Problem: db.f:2855-2860 REPORT-LOCK-WAIT ( n -- ), inside LEAN GENERATED markers, and LOCKED-WRITER (:2866-2883) differ from what lean-habu StableWriter.lean:600-640 emits (a polls count, ( n n -- )), and db.f places SERVED-WRITER between LOCKED-WRITER and WITH-STABLE-WRITER; no check compares them (session memory hunt, 2026-12-26). Joel: "Keep Lean as the source; no hand-editing generated words." Acceptance: lean-habu emits db.f's words byte for byte with its proofs holding, and a lean-habu check fails when the emitted text and db.f's generated region differ. Depends: none. Claim: unassigned.
