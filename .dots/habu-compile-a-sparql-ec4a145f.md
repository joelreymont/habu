---
title: Compile a SPARQL query in time in line with its length
status: open
priority: 2
issue-type: task
created-at: "2027-01-02T11:39:22.260606+01:00"
---

Problem: 11 shapes of query compile to SQL in about the square of their length, 8 to 61 billion instructions at 6,400 items, so COMPILE-IN (src/lib/sparql/emit.f) still bounds a compile at MOST-MAPPED, 1 MiB. Disjoint patterns, constants, patterns of one subject, objects and OPTIONALs walk the group's other patterns again for each (+SCOPE-READS, +NODE-READS); BINDs (STAND-AT-END?, RAISES?); EXISTS (READ-ORDERED?) and NOT EXISTS; MINUS (MINUS-STEP); path walks (VARIES?, READS-ANY?); sub-SELECTs (+PARTS-AFTER), whose memory also grows faster, 570 MB at 6,400. Zen and Tender parse and never compile (2027-01-02). When the limit goes, two things must come back, as a compile within 1 MiB reaches neither: table numbers wider than 16 bits and a rejection past the 65,535 parameters one PostgreSQL call takes. Acceptance: each shape compiles in time and memory in line with its length, held by a growth test, and the limit goes with its rejection. Depends: none. Claim: unassigned.
