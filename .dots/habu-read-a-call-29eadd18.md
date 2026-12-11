---
title: "Write a native spread arm once"
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T16:37:27.318547+01:00"
---

Problem: each FILTER test is written once per compile (hunt rd5h, /tmp/carl-rd5), but COLUMN-ARM+ (src/lib/sparql/emit-expression.f:1717) writes each native spread arm twice: MARK-NATIVE's trial (:1681, inside IN-TRIAL emit-parameter.f:187) writes it to compare with the arm over a term, cuts the work arena, and ARM+ (:1734) writes the same text again (q953: 27 arms per compile, 3 NATIVE-ARGUMENT walks each). Keeping the trial's text needs a trial whose parameters, texted entries and strings can be kept. Acceptance: first, the instructions the second write costs on the eight rd cases (probe: append the trial's rel with +REL in place of ARM+); if under 1% of every case's compile, this dot is deleted with no change; else each native arm written once, statements identical. Depends: none.
