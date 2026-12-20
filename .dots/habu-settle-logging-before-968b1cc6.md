---
title: Settle logging before a throw callers catch
status: open
priority: 2
issue-type: task
created-at: "2026-12-20T17:20:44.103830+01:00"
---

netlog lane (2026-12-20, swai /tmp/stuart-netlog): log.f:2-5 says a failure its callers catch to go on is stated on the throw with REASON:STOP and not logged. Two net cases log first and are caught to go on: bearer logs an error and throws E-REJECTED, which web-session.f:938 REFRESHED treats as the session gone; model.f's REPORT logs a warn before E-INCOMPLETE, which agent.f:676-686 turns into a cut reply at max_messages. test-issuer-test.f:1059 tests the logged-before-throw design. Either the contract allows these (say so in log.f) or they change.
