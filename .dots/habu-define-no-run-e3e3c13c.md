---
title: Define no run-to-done word for a stepped machine
status: open
priority: 2
issue-type: task
created-at: "2026-12-03T23:15:25.160784+01:00"
---

Problem: src/lib/fsm.f:316-320 DEFINE always defines <NAME>, which calls <NAME>-STEP until it answers true. A machine its caller steps across turns (Maki's viewer.f FIT, one step per frame) gets that word too, and calling it would run the machine whole in one turn: a word nothing may call. Acceptance: a DEFINE table can state that its caller steps the machine, and DEFINE then defines no <NAME>; docs/forth.md's FSM entry states it; a test covers a stepped table. Depends: none. Claim: unassigned.
