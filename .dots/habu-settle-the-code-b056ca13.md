---
title: Settle the code publish span check across arches
status: open
priority: 2
issue-type: task
created-at: "2026-12-23T10:32:51.806952+01:00"
---

Problem: x86-64 PUBLISH, (src/habu/kernel-x64.f:2108-2123) rejects at run time a span below the code band or past the region; arm64 BCODEPUBLISH (src/habu/habu1.f:3000-3024) checks only that the destination is CP. AGENTS.md: no runtime checks, checked statically; machine asymmetry is a defect. Acceptance: both arches do the same: callers bound the span statically and neither checks at run time, or the reason one must is shown. Depends: none. Claim: unassigned.
