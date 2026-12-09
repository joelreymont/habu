---
title: "Order a run's items without copying them twice"
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T00:34:28.960634+01:00"
---

Problem: CONNECT (src/lib/sparql/emit-fold.f) copies every item of a run of two or more twice, record by record (COPY-RUN, then each picked copy back), about 7 instructions per field over some 27 fields; the link fetch packed its count into ITEM-PARTS only to avoid a field's copy cost (fetchrv finding 2). Acceptance: an item that keeps its place is not copied and a moved one is copied once; written SQL identical; no corpus compile costs more. Depends: none.
