---
title: Scan the name and row maps only up to what was written
status: open
priority: 2
issue-type: task
created-at: "2026-12-16T23:53:51.874860+01:00"
---

Problem: SIG-RAW-SEAL and QUOT-LETTERS-END (src/core/checker.f) loop over the whole NMAP-CAP and ROWMAP-CAP, though NMAP-HW and ROWMAP-HW (since dd877730 and change ltrtluvxumup) bound the cells written since the last reset. Acceptance: both loops stop at the high-water mark; the 9351 programs identical; the Zen load's instructions not higher. Depends: none.
