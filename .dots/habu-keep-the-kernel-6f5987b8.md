---
title: Keep the kernel builder out of hb
status: open
priority: 2
issue-type: task
created-at: "2027-01-01T13:06:03.258155+01:00"
---

Problem: hb carries the files that assemble its kernel and both the code and the unit they lay, about 0.9 MB of 8.8, and a build's peak memory rose by 9 to 14%, though nothing in a finished hb calls them (an engine's space is written whole, src/habu/link-copy.f). Acceptance: hb holds none of it, with one path for the kernel's object still. Depends: none. Claim: unassigned.
