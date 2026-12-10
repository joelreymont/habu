---
title: Report a memory profile
status: closed
priority: 2
issue-type: task
created-at: "2026-12-10T20:55:09.560569+01:00"
closed-at: "2026-12-11T01:24:03.945212+01:00"
blocks:
  - habu-snapshot-resident-mem-9a676ed8
---

Problem: the memory profiler's file has no reader (design /tmp/stuart/memprof-plan.md, slice 3). Acceptance: `hb --load tools/memory-report.f -- FILE` prints the header, the container table and rows by allocating word with their top callers for the peak and last snapshots, also for a killed program; it refuses a file whose containers do not sum to Rss or of another engine; docs/forth.md "Profiling", docs/debugging.md and tools/AGENTS.md name it; on the fetcher check's clean load the parts sum to Rss with 0 KB over. Depends: slice 2. Claim: unassigned.
