---
title: Settle whether a stripped program reaches def-open
status: open
priority: 2
issue-type: task
created-at: "2026-12-02T12:02:03.474725+01:00"
---

Problem: a stripped program holds 0 in TYPES-WL-CELL and runs no lookup (src/habu/boot-cells.f), and the link rejects the words that reach the record writers through WL-PROBE (src/habu/link-band.f UNSAFE-NAME?). The global define-word (src/core/effect.f:97-98) runs DEFINE-RUN, which calls def-open, through the stored address PROVIDED-XT:DEFINE-CELL, which the link's walk does not follow, and define-word is not in UNSAFE-NAME?. Acceptance: a stripped program that calls define-word is rejected when linked, or is shown unable to reach def-open, by a test. Depends: none. Claim: unassigned.
