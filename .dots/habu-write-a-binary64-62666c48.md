---
title: Write a binary64 number in the JSON writer
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T13:35:56.029625+01:00"
---

Problem: Habu's JSON writer has no word that writes an f64 as JSON; Maki writes one in two places by combining F64-TEXT:FORMAT with JSON:WRITE-RAW in MEM:WITH-BYTES itself (Maki src/element.f NUM and the ops writers' F64-W, from Maki lane/w1-report.md). Acceptance: one JSON word writes an f64 as its shortest round-trip text (rejecting NaN and infinities with its own code), with no allocation per call, tested against F64-TEXT:PARSE round trips; Maki's two copies call it. Depends: none. Claim: unassigned.
