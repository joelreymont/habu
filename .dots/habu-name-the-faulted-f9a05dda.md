---
title: "Name the faulted word on arm64's fault resume"
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T16:58:31.981854+01:00"
---

Problem: when a sample lands where a faulted word recovers ((LFAULTREC)), x86-64 names PB-LEAF<-PB-W (RESUME-RETURN pushes the faulting pc and the walk takes the cell above), while arm64 names PB-W, missing the faulted leaf, since its crash handler resumes with the faulting code's own lr (src/habu/crash.f C-CRASH-THROW); the fault probe /tmp/jb-x86l4s/probe/fault.f differs by machine. Acceptance: both machines name the same chain at a fault resume, without a false edge (the earlier C-CRASH-RETURN named a false caller). Depends: none. Claim: unassigned.
