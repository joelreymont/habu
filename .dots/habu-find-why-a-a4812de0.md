---
title: Find why a 172-name ENUM costs 11 ms to load
status: active
priority: 2
issue-type: task
created-at: "2026-12-10T23:04:04.389040+01:00"
---

Problem: src/lib/unicode/script-data.f's ENUM of 172 names with DERIVE eq and DERIVE hash takes 14.9 ms CPU to load alone against 3.7 ms for an empty program (about 65 microseconds a name), 95% of the file's load (measured /tmp/stuart/table-fold/time-script.txt). Acceptance: the cause is found and reproduced in a script under scratch, named at its words; its fix is a second dot. Depends: none. Claim: agent=worker workspace=.jj-ws.noindex/enum-cost.
