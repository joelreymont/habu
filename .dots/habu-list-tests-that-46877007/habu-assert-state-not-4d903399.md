---
title: Assert state, not wall time, in x86-64-kernel-syscalls
status: closed
priority: 2
issue-type: task
created-at: "2026-12-07T14:30:00.670447+01:00"
closed-at: "2026-12-07T14:41:53.265733+01:00"
---

Problem: the census /tmp/jerry-kai/walltime-census.md lists assertions in x86-64-kernel-syscalls that fail when elapsed wall time passes a bound; a loaded host fails them without a defect. Acceptance: each listed assertion asserts what the case means to show from state the test can read, or thread CPU time for a cost bound, never an upper bound on wall time; any sleep used to wait for a state polls the state instead; the file passes with its process stopped for seconds mid-case. Depends: none. Claim: unassigned.
