---
title: Carry no data zeros a run does not need
status: open
priority: 2
issue-type: task
created-at: "2026-11-30T08:12:59.142412+01:00"
---

Problem: a stripped Linux program's file carries every DATA page that holds a nonzero cell, zeros included (src/habu/link-data.f PAGE-RUNS, PAGE-BYTES :419), and DATA mixes stored cells with large zero storage, so stored cells spread thinly over pages; arm64 pages are 64 KiB (an image must run on 64 KiB-page kernels), so niwad's 121 KB of stored data costs 9 pages: 468416 of its 1048576 bytes are carried zeros (x86-64: 144800 of 667648). Acceptance: a program's file carries no zero bytes a run does not need, on both targets; one arm64 image still runs on every page size; a table a program only reads still shows as file pages. Depends: none. Claim: unassigned.
