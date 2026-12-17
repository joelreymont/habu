---
title: "Find why the Zen load's per-word counts vary between runs"
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T08:55:03.081581+01:00"
---

Problem: exact hardware-breakpoint counts of one engine on the same Zen load differ between runs at 6 of 3724 addresses, by up to 0.02% (R-RES 26276985 against 26273753; census /tmp/jb-callcost, master af176e46); the checker's work should not depend on the run. Acceptance: the cause found (an address-dependent hash or order, time, ASLR, a race) from a reproducer that shows two runs differing, and fixed where it makes the checker's work depend on the process, or shown harmless with the reason; the 9351 programs identical. Depends: none.
