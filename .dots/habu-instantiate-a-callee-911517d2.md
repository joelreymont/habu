---
title: "Instantiate a callee's ground signature once"
status: open
priority: 2
issue-type: task
created-at: "2026-12-16T14:12:19.568803+01:00"
---

Problem: E-INST-FROM (src/core/checker.f near :19444) instantiates a callee's signature node by node on every call, ground parts included (1.4% self, 2,415,412 calls, 9.9 per EFF-APPLY) (Zen load profile on master d1220161, /tmp/jb-zenprof). Acceptance: ground parts shared instead of copied per call, exact (every verdict and message unchanged on the 9351 programs), the Zen load's instructions lower and cycles no higher. Depends: none.
