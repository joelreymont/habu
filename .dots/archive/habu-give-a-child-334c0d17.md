---
title: "Give a child's output to the caller piece by piece"
status: closed
priority: 2
issue-type: task
created-at: "2027-01-01T06:15:44.370843+01:00"
closed-at: "2027-01-01T06:57:16.384822+01:00"
---

Problem (jorge, kiba): PROCESS:RUN captures a child's stdout or stderr only into a fixed span (pipe, head) or whole, so a child's JSON answer cannot go to JSON:FEED as it arrives. Acceptance: RUN hands each piece read to the caller's quotation, holds no more than one piece, and ends the child's tree and reaps it when the quotation throws. Depends: none. Claim: unassigned.
