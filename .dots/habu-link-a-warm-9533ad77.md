---
title: Link a warm build without re-importing the kernel
status: open
priority: 2
issue-type: task
created-at: "2026-12-24T06:25:26.591450+01:00"
---

Problem: a warm build spends 89% of its time importing the ~255 cached kernel parts again: re-hashing each part's seal with sha256 (~11%), publishing its code (one icache flush per part), checking its header, to link a 104 KB program (file-objects: 181 warm builds, median 0.32 s, 64 s total; /tmp/jerry-bugs/measure-slow.md, 2026-12-24). tools/check.f also compiles its closure from source in every process (81 ms, 93.5% compiling), and every verifier child compiles check-verify-child.f (15 ms vs 4 ms bare). Acceptance: a design (Fable) and its lanes: a warm build, a check.f run and a verifier child each pay for the kernel and their own tool once per engine, not per process; warm = cold. Depends: none. Claim: unassigned.
