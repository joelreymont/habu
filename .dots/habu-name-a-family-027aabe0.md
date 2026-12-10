---
title: Name a family term without copying its name
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T20:23:01.741415+01:00"
---

Problem: src/core/checker.f MK-PARAM (about :2637 on 409c9215) copies the family's name into the TERM-NAMES pool for every parameter term, though a family term's name is its registry entry's (196 of 29,879 samples on the Zen load). Acceptance: a family term names its registry entry; TERM-NAMES no longer grows per family term; every message unchanged. Depends: none. Claim: unassigned.
