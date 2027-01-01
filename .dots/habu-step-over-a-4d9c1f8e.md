---
title: Step over a long JSON string a word at a time
status: open
priority: 4
issue-type: task
created-at: "2027-01-01T17:50:04.704928+01:00"
---

Problem: ESCAPE-SKIP (src/lib/json/read.f:777) takes 34 instructions for 8 bytes of a string with no escape in it, and JSON:INDEXED records where no long string ends, so each walk of an indexed document reads it again: 3.8 to 7.6 % of an import of 86,000 samples. Acceptance: a walk over an indexed document passes a long string by its recorded end, and the scan of a new one costs under 10 instructions for 8 bytes. Depends: none. Claim: unassigned.
