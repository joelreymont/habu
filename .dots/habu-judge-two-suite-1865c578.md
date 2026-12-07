---
title: Judge two suite cases without a clock
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T00:27:32.341426+01:00"
---

Problem: two cases fail on a loaded host because each compares elapsed time with a fixed limit. src/lib/net/curl-test.f TEST-NO-EXPECT-WAIT wants a 2 MiB POST done within 500 ms, to show that curl sent no Expect header and waited for none; src/lib/pg-pool-test.f AWAIT-GONE, under CLOSE-DRAIN-CASES, gives a drain 5 s (DRAIN-NS). Both failed in one run at a load of 160 and passed in the next. Acceptance: each case judges the behaviour itself, such as the request the server received, or waits for the event with no limit but the suite's; neither can fail from load alone; each still fails when the library's behaviour is broken. MAIN-POLLING? in curl-test.f stands beside MAIN-ASLEEP? in src/lib/test/wait.f. Depends: none. Claim: unassigned.
