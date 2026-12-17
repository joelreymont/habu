---
title: "Keep a just-homed local's register as its holder"
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T14:22:36.754502+01:00"
---

Problem: HOME-PUT (src/habu/t0.f near :1122) moves a local into its home without recording that the source register still holds the cell, and KEY-CELL (near :2352) returns the home first, so a just-bound homed local passed straight to a call is moved back out of its home (found by tim's float-call design). Acceptance: the source register is a holder of the cell after HOME-PUT where it still holds it, KEY-CELL prefers a holder, and CROSS, RESTORE and HEAD-FACTS (HEAD-FLOATS included: its `CACHE-KEY @ 0 >=` would keep a float vreg holding a home key and RESTORE would load slot 2^40+h) handle the home key (CROSS's SLOT-FL! never gets a 2^40+h key); the 9351 programs identical; the Zen load's instructions lower. Depends: habu-make-a-replay-9685b5b8.
