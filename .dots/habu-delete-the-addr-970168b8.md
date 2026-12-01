---
title: Delete the address-site origin plumbing
status: open
priority: 2
issue-type: task
created-at: "2026-12-01T15:49:42.028068+01:00"
---

Problem: src/compiler/native/emission.f ADDR-SITE-ORIGIN@ (:131) has no caller, so the origin each address row records is written and never read: src/habu/t0-place.f :197 and t0-wasm.f :213 pass it to EMIT-ADDR-ROW+ (t0-x64.f :250 and t0-arm64.f :271 pass -1), which stores it in ADDR-ORIGIN-BUF (emission.f :36, :201-205); the WORD-CALL comment in src/habu/t0.f near :2248 describes a use that does not exist. Acceptance: ADDR-ORIGIN-BUF, ADDR-SITE-ORIGIN@ and the origin operand of EMIT-ADDR-ROW+ and its callers are gone, the t0.f comment says only what the code does, the engine reaches its fixpoint and a warm build equals a cold one. Depends: none.
