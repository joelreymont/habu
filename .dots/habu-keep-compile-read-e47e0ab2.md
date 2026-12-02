---
title: Keep compile-read recording out of stripped programs
status: open
priority: 2
issue-type: task
created-at: "2026-12-02T13:24:04.558463+01:00"
---

Problem: src/lib/fs-list.f:50,58, src/lib/fs.f:362,369 and src/os/env-base.f:77 call COMPILE-READS words whose guard is a run-time test of the recording status (src/core/compile-reads.f:341-342, :348-349; ENV+ :249 has none); a stripped program never records. Acceptance: a stripped program that uses FS and GETENV links no COMPILE-READS code; checked statically, no run-time test. Depends: none. Claim: unassigned.
