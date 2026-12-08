---
title: Say why ADD-ROUTE rejects a route
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T11:55:16.680107+01:00"
---

Problem: HTTP:ADD-ROUTE (src/lib/net/http-router.f about :224-231) throws E-ROUTE with no reason for each of its four causes: a method that is not a token, an empty pattern, a pattern not starting with `/`, and a route an earlier route of its method covers; the caller cannot tell which. Acceptance: each rejection states its reason (what was expected, what was found: the byte and its offset for a method, the covering route for a covered one, and the fix) through REASON:STOP, each a test in src/lib/net/http-test.f comparing the text. Depends: the one reason word for a found byte (reasonbyte lane) lands first. Claim: unassigned.
