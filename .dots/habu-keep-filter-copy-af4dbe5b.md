---
title: "Keep FILTER-COPY's bindings past its region"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T11:51:06.675830+01:00"
---

Problem (by reading): FILTER-COPY (src/lib/sparql/emit-fold.f) ends region a and then compiles FILTERs over a shallow copy of bindings whose slots and aliases may sit in that region; END-REGION zeroes what the region held (src/lib/sparql/region.f). Acceptance: a test whose FILTER reads such a binding shows whether its slot or alias lies in the ended region; where it does, it is allocated where it lasts and the test fails on master. Depends: none.
