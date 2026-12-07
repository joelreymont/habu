---
title: "Measure ENTRY-OF's share of a build"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T10:53:52.456473+01:00"
---

Problem: src/habu/linker.f:2590 ENTRY-OF scans every address-cell entry, once per changed cell (SCRATCH-CELL? :2602 from CELL-CHANGED :2607) and once per store in STORES+ :2692, so it grows with what lies below the part. Acceptance: its self and inclusive share of a cold engine and a cold Maki build from tools/build-profile.f; if it is above one percent, it answers in time that does not grow with the entries. Depends: none. Claim: unassigned.
