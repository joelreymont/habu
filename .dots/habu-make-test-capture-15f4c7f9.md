---
title: Make TEST-CAPTURE-EARLY-EOF independent of scheduling
status: active
priority: 2
issue-type: task
created-at: "2026-12-15T21:01:06.010177+01:00"
---

Problem: src/lib/process-test.f TEST-CAPTURE-EARLY-EOF failed once in five runs starved to 2% of a CPU (F134 expected 2 got 1, F135 ok vs ob), seen with /tmp/stuart/with-tick/bin/starved.sh; unconfirmed guess: PT-EOF-START starts the short deadline at stdout's first byte and a starved child's second byte comes after it. It sets no T-LABEL, so its failures print under the previous test's label. Acceptance: the cause confirmed by the reproducer and removed from the test, not by a longer deadline; the test has its own label; five starved runs pass. Depends: none. Claim: agent=stuart workspace=.jj-ws.noindex/early-eof.
