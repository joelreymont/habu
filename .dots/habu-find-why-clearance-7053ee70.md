---
title: "Find why clearance's LATE case fails in the full suite"
status: active
priority: 2
issue-type: task
created-at: "2026-12-17T12:24:22.822274+01:00"
---

Problem: the clearance suite's case 'a launch slower than the limit leaves /open open' (clearance-test.f LATE, LATE-MS 1000) threw E-FS-TIMEOUT 'Page.navigate: no reply within the time limit' in the full suite at load 65-182 on 2026-12-17 and passed alone; the cause is not shown. Acceptance: a reproducer and a measured cause; its fix is a second lane. Depends: none. Claim: agent=worker workspace=.jj-ws.noindex/late-hunt.
