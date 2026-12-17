---
title: "Drop chrome-test's detach timing bounds"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-17T23:34:20.909199+01:00"
closed-at: "2026-12-17T23:38:04.980149+01:00"
---

Problem: chrome-test.f DETACHED asserts its SEND ended quickly, which holds with or without the detach fix (the fake's exit ends it with E-CLOSED as quickly), and KEPT gives its fake QUICK-MS to fork and exit, which a starved host turns into E-FS-TIMEOUT. Acceptance: the timing assertion and QUICK-MS are gone and KEPT's SEND waits under DETACH-MS; the codes the cases assert still catch the fix's loss. Depends: none. Claim: agent=worker workspace=.jj-ws.noindex/detach-bound.
