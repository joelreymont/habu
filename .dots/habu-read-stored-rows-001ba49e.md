---
title: Read stored rows in the remaining shape readers
status: open
priority: 2
issue-type: task
created-at: "2026-12-15T11:43:40.681394+01:00"
---

Problem: after stage 1 of habu-open-a-held-cafdd056 (b8ee03ca), four walks that need only a quotation's shape and the identity of its variables and atoms still open each held copy they pass (Q>DIN), so a shared chain still costs them one copy per occurrence: NLINEAR-SPREAD*, ROOT-NEEDS*, NP-COLLECT-TERM and SITES in src/core/checker.f (found by the review of b8ee03ca). Acceptance: each reads stored rows (QS>DIN and siblings) and stamps each quotation it finishes, or the reason it needs a copy's own terms is shown and it joins stage 2's identity readers in habu-open-a-held-cafdd056; the held-chain reproducers that reach them (v1, v8, qq: /tmp/qopen-probe) open fewer copies, measured; a WORK test that fails on master where a reader's growth changes; every verdict and message unchanged on the 9351 programs; the Zen load not rising; the nine suites pass. Depends: habu-find-a-shared-6a7e655c (ROOT-NEEDS*).
