---
title: Find why a kept HTTP connection fails under load
status: open
priority: 2
issue-type: task
created-at: "2026-12-06T22:55:42.159882+01:00"
---

Problem: src/lib/net/http-test.f run 6 at a time on a busy spark fails about 1 run in 150: on master 014a73c4 the case 'an idle kept connection holds up no other peer' (:2537) got an empty transcript; on the AIO change, assert 137 'a kept connection's next request is answered' was false. Logs: /tmp/jerry-kai/kept. Acceptance: the cause named as path:line with the steps that lose the request, fixed there, and 300 runs under the same load with no failure. Depends: none. Claim: unassigned.
