---
title: "Place T0 code so a word's address does not cost cycles"
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T03:23:07.780426+01:00"
---

Problem: on neubau (Apple cores, Linux) the same compile runs 1-2.5% slower when the code before it moves: a SPARQL lane whose instructions per compile equal base within 5k of 55M took +158k cycles, all in SPARQL:ROOT-HOLDS? (src/lib/sparql/emit-expression.f) and the quotation ROOT-OF runs, code the lane never touched; inert padding before the lane's first new word moves the gap between -71k and +207k cycles, and a shift of exactly 128 bytes still changes it, so the cause aliases at a stride above 128 bytes. Indirect and return mispredicts rose 550 to 971 and 558 to 941 per compile. Reproducer: /tmp/carl-gur on spark (sweep.sh, evab.sh, prof1.f). Acceptance: the structure that aliases is named with evidence, and T0 places code so that moving unrelated code changes a compile's cycles by no more than run-to-run noise; the sweep shows it. Depends: none.
