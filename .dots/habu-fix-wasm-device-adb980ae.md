---
title: Fix wasm-device heap growth from the block heap claim
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T21:13:12.890718+01:00"
---

Problem: master c3da80e8's wasm-device fails test/wasm/heap-test.f:79 BOUNDED: memory 3276800 to 105054208 bytes for highest live 80239311 (ratio 1.255 > 1.25); b47fda80 gives 101384192 (1.209); first bad commit a9dd07e5 (block heap claim), 3670016 bytes more for the same live bytes. Acceptance: wasm-device passes with the cause fixed in the heap, not the bound raised. Depends: none. Claim: agent=carl workspace=.jj-ws.noindex/carl-hw (hunt).
