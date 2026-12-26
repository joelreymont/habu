---
title: "Seek a store's keys in place, as GET reads"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-26T22:23:06.308121+01:00"
closed-at: "2026-12-26T22:59:09.817328+01:00"
---

Problem: DB:SEEK copies every page on its way down while GET reads in place: a random seek 2,820 instructions vs GET's 1,437 (carl, /tmp/carl-jerry-1226c.md item 3). carl's in-place change exists for the smaller branch (Habu lpukowwv 0e50ac04, unpushed) and needs lean-habu to generate it for master (/tmp/carl-wave/report-seekin.md). Acceptance: SEEK reads in place, generated from lean-habu with its proof; random seek within ~5% of GET's instructions; carl's 13,459 drawn seeks agree with today's SEEK. Depends: none. Claim: unassigned.
