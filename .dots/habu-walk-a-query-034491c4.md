---
title: "Walk a query head's aggregates once"
status: open
priority: 2
issue-type: task
created-at: "2026-12-12T01:26:20.808103+01:00"
---

Problem: +QUERY-HEAD (src/lib/sparql/emit-reads.f:578) walks each aggregate call twice, in QUERY-AGGREGATES' +NODE-READS (:587) and again through its alias in +PROJECTION-READS, +CELL-READS, +BOUND-READS and +READS-WHERE (:588); and AROUND-NAMES (:699) keeps its result per level only, so +SUBQUERY-READS of the base (:711) runs a level's head again for each new sub-SELECT below it (Tender's similar-lots query /tmp/carl-pfl/l1385.rq: +QUERY-HEAD 516 and +READS-WHERE 528 syntax reads; levels 6 and 3 rerun for NEEDED cells 186, 440, 777, 858; hunt /tmp/carl-rwk). Acceptance: each aggregate and each level's head walked once per compile, no memory per syntax node, SQL identical on the corpus and l1385. Depends: none.
