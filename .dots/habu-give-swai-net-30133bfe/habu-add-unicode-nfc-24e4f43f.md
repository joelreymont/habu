---
title: "Add UNICODE:NFC"
status: open
priority: 2
issue-type: task
created-at: "2026-12-03T12:47:40.084378+01:00"
---

Problem: swai compares approval text after NFC (Printing.fs:12; the decomposed 'Schválené' case); unicode/decompose.f decomposes one level only. Acceptance: UNICODE:NFC ( str ^VEC:vector<u8> -- ) composes to NFC from the pinned data; a test passes Unicode's NormalizationTest NFC column. Depends: none. Claim: unassigned.
