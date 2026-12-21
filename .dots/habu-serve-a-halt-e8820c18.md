---
title: Serve a halt inside a regex match
status: open
priority: 2
issue-type: task
created-at: "2026-12-21T21:26:12.490808+01:00"
---

Problem: REGEX:FIND-FROM's only interruption is its per-offset deadline test (src/lib/regex.f:1487); with deadline 0 (Zen dropped its query deadline) a TASK:HALT does not reach inside one match: (?:[a-z]+ +){200}x over 256 KiB ran 2050 ms, linear in the text, and HTTP:STOP's kill waits it out (carl, /tmp/carl-jerry-asks.md item 1). Acceptance: a pending halt is served at that per-offset point (no deadline needed); a test halts a long match and the task ends within one offset step. Depends: none. Claim: jerry.
