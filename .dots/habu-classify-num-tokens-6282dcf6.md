---
title: "Classify number tokens through NUMERAL:READ alone"
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T15:34:51.519962+01:00"
---

Problem: the checker scans a token's numeric shape itself (src/core/checker.f NUM-CLASS and its DIGITS-END and DIGITS-TAIL?) beside NUMERAL:READ, so two readers of one grammar can disagree. Acceptance: the checker decides whether a token is a number literal by NUMERAL:READ and keeps no shape scan of its own; its suites pass. Depends: Read decimal floats of any length.
