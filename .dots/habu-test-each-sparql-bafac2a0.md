---
title: Test each SPARQL candidate record once
status: open
priority: 2
issue-type: task
created-at: "2026-12-02T13:09:43.526783+01:00"
---

Problem: src/lib/sparql/emit-candidate.f TRY-MERGED and TRIPLE-ITEM test every record in FITTING, then again in TRIPLE-CHOICE; HOLDS-TRIPLE? (via FITS?, TERM-SAME?) rewrites the triple's term through the JSON writer (emit-parameter.f TERM-JSON) and LISTED-KEY? rebuilds its key name (KEY-NAME) per record; emit-item.f tests every record a third time for a triple an IN lowers. On a 60-triple query over Zen's sized-a description these are 39% of a 3.1 ms compile. Acceptance: each record is tested once per triple, the triple's term forms are computed once, compile time measured lower, SQL byte-identical. Depends: none.
