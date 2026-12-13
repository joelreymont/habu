---
title: "Divide in a dynamic store's reserve only when it grows"
status: open
priority: 2
issue-type: task
created-at: "2026-12-13T02:33:20.979574+01:00"
---

Problem: DYNAMIC-STORAGE:RESERVE (src/lib/dynamic-storage.f or its engine copy) divides on every call (count MAX-BYTES width /) though the result matters only when the store must grow; after 'Check a token's array room once per token' its other callers still spend 0.70% of tenderd's instructions there (/tmp/jb-rcap). Acceptance: the division only on the growth path; the Zen, tender and tenderd loads' instructions fall by about that share; the loads' output and the 9351 checker programs unchanged; stage 3 = stage 4; the nine suites pass. Depends: none.
