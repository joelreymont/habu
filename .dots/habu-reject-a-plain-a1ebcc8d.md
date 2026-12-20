---
title: Reject a plain value a body store would read as a body
status: open
priority: 2
issue-type: task
created-at: "2026-12-20T23:14:17.213642+01:00"
---

Problem: in a store that holds bodies, BODY-ENTRY? (src/lib/db.f:1460, and NATIVE-COMPACTION:BODY-ENTRY from lean-habu BodyAdmission.lean:30 / CompactionStep.lean:37) counts any positive value at a positive key as a body position, while PUT (db.f:1865) accepts one: the collector then throws E-CORRUPT (COPY-COST :2213, BODY-PAGE :1474) or silently rewrites the plain value (COPY-PAGE :1737), and DB:VERIFY can pass it as a 0-byte body. The contract is only PUT-BODY's comment (:1889-1890). Reproducers: Maki's /tmp/tim-van/bodyhunt/repro (probe2i.f warns, probe3i.f control, probe4.f silent rewrite). Neither Maki's STORE nor Zen's NATIVE-RECORD writes such entries (Maki hunt bodyhunt, 2026-12-20). Acceptance (settled, shape A): PUT rejects a key and a value both above 0 whenever the store holds bodies (a new ERROR:CODE), the first PUT-BODY into a version-1 store rejects a store already holding such entries, in the Lean model and the generated code alike; no format change; db-serve-test.f's seeding (:346-347) no longer mixes them; a test of each rejection. Depends: none. Claim: tim, lane h6b.
