---
title: Cut Wasm slot stores no load reads
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T03:56:24.921913+01:00"
---

Problem: src/habu/t0-wasm.f:330 SLOT-STORE never files its store with STORE-SITE, so CUT-UNREAD never cuts a Wasm store of a slot nothing reads (`local.set 22/23` with no `local.get` in LT1's Wasm text). Acceptance: Wasm cuts the stores of unread slots as arm64 and x86-64 do. Depends: none. Claim: unassigned.
