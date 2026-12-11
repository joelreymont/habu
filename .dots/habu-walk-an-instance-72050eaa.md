---
title: "Walk an instance's mapped tails once per shape"
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T13:14:29.038229+01:00"
---

Problem: RENEWS? keeps what it found of a stored shape only while the copy pairs it reads, the pairs, the opened binder and every binding stand (src/core/checker.f, RENEWS?). Each instance walk maps fresh tails and follows binds, so it walks again the deep stored rows of each lazy copy it meets: from 16 to 64 levels RUN2's time grows about 51x while its opens grow about 16x, the square of the levels. Acceptance: from 16 to 64 levels, RUN2's, TK2's and EXE's time grows no faster than their opens; every verdict and message unchanged on the 9000 generated programs, the width family and p1. test/signature-nesting.f TWINS asserts 16 against 32 levels under 8x again. Depends: none. Claim: unassigned.
