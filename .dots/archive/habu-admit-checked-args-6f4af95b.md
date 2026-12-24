---
title: Admit checked arguments without copying them
status: closed
priority: 2
issue-type: task
created-at: "2026-12-24T06:51:27.059908+01:00"
closed-at: "2026-12-24T06:54:45.405510+01:00"
---

Problem: JSON-SCHEMA:ADMIT (src/lib/json-schema.f:2438) writes the checked value anew into the caller's vector (WRITE :2402) even where no number needs rewriting: 1.33 times a large tools/call's file in zend (carl /tmp/carl-jerry-1224c.md item 1; evidence /tmp/carl-wave/report-upbytes.md). Acceptance: where no number is rewritten ADMIT answers the value's own text with no copy, byte-identical to today's answer; a large argument's peak memory measured before and after. Depends: none. Claim: unassigned.
