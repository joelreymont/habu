---
title: "Let a catch's body drop a stale cell"
status: open
priority: 2
issue-type: task
created-at: "2026-12-31T14:48:16.326517+01:00"
---

Problem: over a cell an earlier catch left stale, [: drop 5 ;] catch is E-STALE-READ at the catch, though drop reads nothing. Acceptance: it is accepted, and a body that reads the cell is still rejected at the read. Depends: none. Claim: unassigned.
