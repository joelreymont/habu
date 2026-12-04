---
title: Open any number of GENIO devices
status: closed
priority: 2
issue-type: task
created-at: "2026-12-04T14:50:04.219626+01:00"
closed-at: "2026-12-04T20:33:52.814348+01:00"
---

Problem: GENIO's engine band has 8 device rows (GENIO-ABI DEVICES, WRITE-OFF) and genio-core.f throws GENIO:E-FULL on the 9th device. Acceptance: one WRITE-CELL per task, grow-only chunked rows, a 32|32 handle; GENIO:E-FULL and E-GENIO-FULL deleted; genio-test opens 300 devices; a task made before a device opened writes to it after OUTPUT!; cold and warm builds identical; GenioRows passes TLC. Depends: none. Claim: unassigned.
