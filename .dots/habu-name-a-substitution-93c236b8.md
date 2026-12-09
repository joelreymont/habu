---
title: "Name a substitution's merges without a needless scan"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T23:16:17.267039+01:00"
---

Problem: NAME-SUBSTITUTED (src/lib/sparql/emit-fold.f:2876) runs +FILTER-READS over its FILTERs, whose +NODE-READS (emit-reads.f:127, recursing at :145-146) walks every nested EXISTS group below, before it checks whether any binding could need naming; a k-deep FILTER EXISTS nest scans 4.5k^2 nodes (np3: 30.7M of 60.9M instructions at k=125 on master 0b201772). Acceptance: the scan runs only where a binding can be named; the nest's compile instructions per level no longer grow with k from this word; SQL unchanged. Depends: none. Claim: unassigned.
