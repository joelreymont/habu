---
title: "Retry an ungated compile with the parse's spans"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T19:33:30.939751+01:00"
---

Problem: COMPILE-IN's ARENA:MARK (src/lib/sparql/emit.f ~:754) leaves the parse's listed spans in place and the gated attempt may take from them (BUMP tries spans first, src/lib/arena.f ~:354); GATED-FORK's ARENA:CUT (emit.f ~:748) empties every span class (arena.f ~:32-34, CHOP ~:487), so the ungated retry runs without them: a query whose ungated form fits only with those spans is rejected after a gated crossing, against GATED-FORK's rule that a gate never rejects what fits without it (found by reading in /home/joel/carl-briefs/zen-load/ebrv3-report.txt, not reproduced). Acceptance: a reproducer shows it or shows it unreachable; if reachable, the ungated retry has the arena the ungated compile alone would have had; statements identical; no peak up. Depends: none.
