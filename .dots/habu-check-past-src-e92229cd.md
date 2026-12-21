---
title: "Check past SOURCE-ROOT:ROOT! without running"
status: open
priority: 2
issue-type: task
created-at: "2026-12-21T11:29:16.286379+01:00"
---

Problem: check.f --verify-only stops at SOURCE-ROOT:ROOT! (W-CHECK-STOPPED: "the check stops at SOURCE-ROOT:ROOT! and checks nothing after it in this file or any file that loads it"), so Zen's (src/server/server.f:5), Tender's and kai's entries cannot be checked without running them (seen in jerry's 0= census and lane jz-mustfind). Acceptance: verify-only checks a program that sets its source root, or a documented reason it cannot, with a test. Depends: none. Claim: jerry, lane jb-rootcheck.
