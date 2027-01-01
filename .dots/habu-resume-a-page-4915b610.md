---
title: "Resume a page's walk without naming it all again"
status: open
priority: 4
issue-type: task
created-at: "2027-01-01T17:50:04.692139+01:00"
---

Problem: HTML-STREAM's Q-RESUME (src/lib/html-stream.f:725) rebuilds the name of every open ancestor at each resume: 74 % of the time Zen takes to write a page of 5,000 tables one in another, about 3 s in all. Drawn pages only. Acceptance: resuming at two places that share their ancestors costs by what differs between them. Depends: none. Claim: unassigned.
