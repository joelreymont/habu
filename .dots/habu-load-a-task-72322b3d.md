---
title: Load a task slot on x86-64 without copying the base
status: open
priority: 2
issue-type: task
created-at: "2026-12-21T01:13:52.447097+01:00"
---

Problem: on x86-64 a TASK:+USER slot access is mov rcx,r13; mov rcx,[rcx+15536]; mov [rcx-111264],rdx (3 instructions) where a variable's is 2: the code generator copies the data-base register before loading the area end, where arm64 folds the base into the load (task-slot lane, 2026-12-21; arm64 now 3, same as a variable). Machine asymmetry. Acceptance: on x86-64 a slot read and write cost no more instructions than a variable's (the area-end load addresses [r13+disp] directly), shown on the cross-build's disassembly, with test/t0-addr.f's shape assert covering x86-64. Depends: none. Claim: unassigned.
