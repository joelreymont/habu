---
title: "Hold a store session's storage only during an operation"
status: open
priority: 2
issue-type: task
created-at: "2026-12-26T22:42:25.244882+01:00"
---

Problem: WITH-SESSION (db.f:2661) takes one block (28,872 bytes of handle, its record and three path rooms sized by the root path) for the whole session, and WRITE (:3169) takes its handle before the writer turn (WITH-TURN :2774), so each queued writer and each idle session holds one: 3,000 queued writers held 68 MB more than writers that open after the turn, measured with a block of 45,244 bytes, and freed blocks stay in glibc arenas up to the peak (hunt 2026-12-26; carl /tmp/carl-jerry-1226d.md). Acceptance: a queued writer and an idle session hold no storage; an operation gives back what it took at its end; a small read and a write are not slower; generated words emitted from lean-habu with proofs. Depends: habu-emit-the-store-2173540f. Claim: unassigned.
