---
title: "Measure whether Windows leaves Habu's DATA window free"
status: closed
priority: 2
issue-type: task
created-at: "2026-11-30T10:16:58.339919+01:00"
closed-at: "2026-11-30T10:30:34.227047+01:00"
---

Problem: Habu reserves DATA at a fixed 256 GiB window from 2 GiB; Windows may place the PEB, TEB, main stack or default heap of a fixed-base, non-ASLR console program inside it. Acceptance: a scratch PE run on pulsar many times shows whether reserving the window succeeds at start and where those four lie. Depends: none.
