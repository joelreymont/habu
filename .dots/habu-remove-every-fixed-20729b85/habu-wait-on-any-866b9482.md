---
title: Wait on any number of Windows reads
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T14:50:04.732486+01:00"
---

Problem: Windows AIO and OS-FILE:POLL wait on at most 64 handles (SLOT-MAX, MAX-WAIT, POLL's EINVAL past 64). Acceptance: one read event per task with reset-scan-wait, slot records, a staged wake-entry for POLL writes; a Windows test arms 200 pipes and Q-WAIT returns exactly the written subset; POLL over 100 pipes; WinReads passes TLC. Depends: none. Claim: unassigned.
