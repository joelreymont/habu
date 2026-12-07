---
title: "Bound no AIO deadline past the clock's range"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T19:39:57.284693+01:00"
---

Problem: src/lib/aio.f DEADLINE! (:593) and INTO-CLAIM (:931) compute start + ms * TIME:NS-PER-MS with no bound, so an ms above about 9.2e12 (WAIT-FOREVER's MEM-MAX-N among them) wraps to a deadline in the past and the wait ends at once as timed out. SIGNAL:WAIT avoids it by handing -1; POLL, POLL-INTO, TIMEOUT and every other caller given a huge ms do not. Acceptance: one word computes a record's deadline from start and ms, -1 (no deadline) for a negative ms or one whose deadline the clock cannot hold, used by both sites; a test waits with MEM-MAX-N ms on a pipe that becomes readable and gets ready, not timed out. Depends: none. Claim: unassigned.
