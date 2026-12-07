---
title: "Set bearer's time bounds from its tests"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T18:38:47.540789+01:00"
---

Problem: src/lib/net/bearer.f KEYS-TIMEOUT-MS (5 s) and TOKEN-TIMEOUT-MS (10 s) are constants, so on a busy host a token request or key fetch served late ends web-session-test, test-issuer-test and bearer-test (its WINDOW case then waits for ever); test-issuer-test.f also wants iat within 5 s of a clock read after the answer. Acceptance: both bounds are private cells with today's values, the tests set them past any run as ws-test.f sets WS's, iat is compared with clocks read before and after the request, and the tests pass while their processes are stopped and continued at random. Depends: none. Claim: unassigned.
