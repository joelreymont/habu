---
title: "Stop a reads scan at a sub-SELECT's level"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T11:30:45.927296+01:00"
---

Problem: a sub-SELECT's level does not stop the reads scan (src/lib/sparql/emit-reads.f STOP? :508), so every fold inside a sub-SELECT scans every outer frame again through +SUBQUERY-READS (:481-497), and its records replace the outer frame's (KEEP-LOWER :599-613), whose next fold scans again from level 0: about n^2 level walks for n nested sub-SELECTs that fold (q1388 7 full walks, q1274 8; /home/joel/carl-briefs/zen-load/rm1-report.txt). Design: /home/joel/carl-briefs/zen-load/rwdesign2-out.md. Acceptance: no scan crosses a sub-SELECT's level; each sub-SELECT's list of names read around it is computed at most once per level; a chain of n nested folding sub-SELECTs scans in time linear in n; statements identical; no peak up by more than one 64 KiB chunk; no accepted maximum down. Depends: none.
