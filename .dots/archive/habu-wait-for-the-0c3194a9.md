---
title: Wait for the client in TEST-HTTPS-SILENT
status: closed
priority: 2
issue-type: task
created-at: "2026-12-27T17:50:42.956768+01:00"
closed-at: "2027-01-02T15:35:34.741714+01:00"
---

Problem: src/lib/net/httpc-test.f:972 TEST-HTTPS-SILENT waits without end for its server to accept, but its 100 ms stall can pass before the client has dialled on a loaded machine; the suite then hangs (seen once for nine minutes; with the stall set to 0 the case hangs every time, which reproduces it; /tmp/carl-wave/report-oldpages.md, Checks). Acceptance: the case waits for the event, not a time, and passes with the client held for 5 s and with a stall of 0. Depends: none. Claim: unassigned.
