---
title: Reject an xt or handle read from a cell never written
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T11:45:12.118689+01:00"
---

Problem: zeroed storage read as code or a handle certifies: `TYPED-VARIABLE HK [ -- ]  : V1 ( -- ) HK @ execute ;  V1` executes address 0; so does a `[ -- ]` field of a fresh ALLOC:NEW or HEAP record executed before it is set, and a `hnd` fetched from a zeroed typed cell is a forged handle; DYNAMIC-STORAGE:RESERVE (src/core/dynamic-storage.f :106, public because DYNAMIC-BUFFER's generated code calls it) maps zeroed pages into the caller's typed cell, so `TYPED-VARIABLE PVH ^hnd  variable CTLH  : FR3 ( -- hnd ) 1 PVH CTLH 8 DYNAMIC-STORAGE:RESERVE  PVH @ @ ;` forges one too. Rule Z (habu-delete-null-ptr-7f308de1) covers pointer cells only. Acceptance: each of the four is rejected at the read until the cell is written or its type says it may be empty, each a test; consumers build after it. The rule is lane 3's zero-value rule: a [ ... ] or hnd cell is rejected unless written first or typed option<...>, whose zero is none; the fourth program closes once RESERVE is private (lane 2). Depends: Convert Habu's nulls to the maybe-null family.
