---
title: Compile nested and many-read SPARQL EXISTS within 1 MiB
status: open
priority: 2
issue-type: task
created-at: "2026-11-30T08:51:55.066973+01:00"
---

Problem: on test/sparql/wide-store.json, accepted queries under 16,384 characters peak past 1 MiB at acf7c94a (SPARQL lane carl-f2): 60 nested FILTER EXISTS each with an OPTIONAL ?x and a FILTER on ?x (5,151 characters) at 7,405,568 B, 70 at 9,895,936 B; one EXISTS with an OPTIONAL ?x on both sides and 1,500 tests of ?x at 1,245,184 B; 20 to 40 OPTIONAL variables bound on both sides with FILTERs or BINDs reading all of them at 1.5 to 1.7 MB; about 800 FILTERs of one such variable each at 1,114,112 B. Acceptance: each of these shapes compiles within 1 MiB at the largest size accepted under 16,384 characters, which TEST-HEAVY checks, and statements are unchanged. Depends: none.
