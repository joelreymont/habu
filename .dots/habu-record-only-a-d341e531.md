---
title: "Record only a rows read's columns that reach the statement"
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T23:31:04.427021+01:00"
---

Problem: src/lib/sparql/emit-binding.f +COL records a column under a rows read's alias at every write, including writes whose text the compile later drops (an EXISTS that reads no column of t1-t4 still lists s, p, o under each), so a narrowed read lists columns the statement never reads. Acceptance: each rows read lists only columns its statement's text reads under its alias; answers unchanged; the 1 MiB compile bound holds. Depends: habu-narrow-a-rows-35361764. Claim: unassigned.
