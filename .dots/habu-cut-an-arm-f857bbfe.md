---
title: Cut an arm by its own IN under a union FILTER
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T19:29:27.112850+01:00"
---

Problem: +IN-FIXED (src/lib/sparql/emit-filter.f ~:701-728) skips +FIXED-IN for a non-zero IN class, taking the FILTER to be written natively on the arm; on the per-branch path (JOINED-BRANCH, emit-arms.f ~:913) PASSED (emit-arms.f ~:774-789) writes it once over the arms' UNION ALL as sparql.in, so an unpaired arm keeps rows its own column could cut before its join: on emit-test's two-src store, SELECT ?m WHERE { ?m <sized:weight> ?w OPTIONAL { ?m <sized:code> ?n } OPTIONAL { ?m <sized:note> ?n FILTER(?n IN ("a", "b")) } } writes no IN on u.note. Acceptance: such an arm carries its own native implied IN on its column; answers unchanged; every other statement identical. Depends: none.
