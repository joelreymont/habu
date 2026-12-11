---
title: "Narrow a joined binding's shape as MERGE does"
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T08:29:08.740107+01:00"
---

Problem: JOINED (src/lib/sparql/emit-binding.f) says it leaves b as MERGE would, but it has no WITHIN? arm, so a binding met through a substitution keeps the wider shape where MERGE takes the narrower one (lane nshape). Acceptance: JOINED takes o's narrower shape where MERGE does, keeping b's column; every changed statement reads master's rows or fewer with an equal answer; emit-test passes. Depends: habu-keep-a-group-6589388b.
