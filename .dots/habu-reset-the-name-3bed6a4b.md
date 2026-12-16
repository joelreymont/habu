---
title: Reset the name map only where it was written
status: open
priority: 2
issue-type: task
created-at: "2026-12-16T23:26:14.882262+01:00"
---

Problem: NMAP-RESET (src/core/checker.f) clears all of NMAP's cells at every reset (59,284 resets on the Zen load, about 26M instructions, 0.18%; master ed0589d6) though few are written, and NMAP-SLOT (near :13153) still fills its grown tail with ARENA-CELLS-UNBOUND; ROWMAP was fixed the same way by change mwmqkqrolytu (a high-water mark and ids stored plus one). Acceptance: a reset clears only the cells written since the last one and a grow fills nothing; the 9351 programs identical; the Zen load's instructions lower. Depends: none.
