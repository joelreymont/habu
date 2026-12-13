---
title: "Render a definition's facts text only when it is read"
status: open
priority: 2
issue-type: task
created-at: "2026-12-13T02:04:05.219619+01:00"
---

Problem: FACTS-SAID-AT? costs 3.69% of tenderd's cycles: every definition's facts text is rendered and the text is discarded unless the definition is pending. Measured on Zen, tender, tenderd loads, master 0fc87715 (/tmp/jb-real3/out). Acceptance: the text rendered only where a reader needs it; the three loads' instructions fall by about that share; every verdict and message unchanged on the 9351 checker programs; warm equals cold; the nine checker suites pass. Depends: none.
