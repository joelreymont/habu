---
title: "Hold a store session's storage only during an operation"
status: open
priority: 2
issue-type: task
created-at: "2026-12-26T22:42:25.244882+01:00"
---

Problem: WITH-SESSION (db.f:2622) takes a 45,244-byte block (handle plus four path slots, one never written) for the whole session, and WRITE (:3119) takes its handle before the writer turn (WITH-TURN :2731), so each queued writer and each idle session holds one: 3,000 queued writers hold 68 MB more than writers that open after the turn, and freed blocks stay in glibc arenas up to the peak (hunt 2026-12-26; carl /tmp/carl-jerry-1226d.md). Acceptance: a queued writer and an idle session hold no storage; an operation gives back what it took at its end; a small read and a write are not slower; generated words emitted from lean-habu with proofs. Depends: habu-emit-the-store-2173540f. Claim: unassigned.
