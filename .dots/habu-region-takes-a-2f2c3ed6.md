---
title: Region takes a spare up to twice a record whole
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T11:23:12.638323+01:00"
---

Problem: src/lib/sparql/region.f TAKE-LARGER (:140) gives a record's own block (CHUNK-BYTES or more) a spare of up to twice its size whole. In 'around values' at k=18 (emit-test.f HEAVY-OWN-ROWS) on the union shield, 15360-byte binding vectors took 30720-byte spares 15 times, and two later 30720-byte vectors mapped fresh 32 KiB blocks: the peak rose from 1,032,192 to 1,048,576 with no datum added, set off by the relation record shrinking from 112 to 104 bytes (padding it back restores the peak). Acceptance: a take policy under which that case peaks no higher than with the 112-byte record; across every HEAVY-FAMILY no accepted size goes down and no peak rises against master, and their summed peaks fall; SQL unchanged. Depends: none. Claim: unassigned.
