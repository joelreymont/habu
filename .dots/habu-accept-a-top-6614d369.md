---
title: Accept a top cell above a one-cell catch variable
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T08:23:39.595318+01:00"
---

Problem: the checker rejects E-STALE-READ at the last @ in `: B22 ( -- n ) CS-TICK2 CS-TICK [: nip 0 swap CS-TICK @ 0= if 7 throw then ;] catch drop @ nip ;` (words from test/catch-stale-suite.f's prelude), though the address the catch leaves on top is intact: every throw path only drops or moves the cells below it. The released engine rejects it too. OPEN-WIDTH? is not the cause: every unbound variable it meets here is TVK-MOVED and none answers open. Acceptance: B22 loads, as a quiet candidate (-1 T=) beside B17 in test/catch-stale-suite.f's bundles section, and the suite's stale cases stay rejected. Depends: none.
