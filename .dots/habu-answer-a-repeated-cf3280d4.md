---
title: Answer a repeated span end from the last one
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T00:47:22.751263+01:00"
---

Problem: SPAN-END (src/core/checker.f) costs about 680 instructions a call over 141,007 calls on the Zen load (96M, 0.67%; master 74ffea22, /tmp/jb-prof27/out), and 90.2% of READ-AGAIN?'s calls return the same end as the previous call. Acceptance: a call whose inputs equal the last call's answers from it without the walk, exact; the 9351 programs identical; the Zen load's instructions lower. Depends: none.
