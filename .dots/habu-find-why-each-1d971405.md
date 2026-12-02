---
title: Find why each FFI call claims the region atomically
status: open
priority: 2
issue-type: task
created-at: "2026-12-02T13:24:04.501702+01:00"
---

Problem: src/habu/habu1.f:1927-1954 BCB-ENTER and :1961-1971 BCB-LEAVE (LDAR, CASAL, four published cells) cost ~7.5 of 11.9 ns per foreign call; heap.f:18-40 routes malloc/free through them (20 of 34 ns per allocate/free pair). Acceptance: a reported cause, from the callback protocol (habu1.f ~:2145), of whether ownership can be held for a thread's life; the fix is a second dot. Depends: none. Claim: unassigned.
