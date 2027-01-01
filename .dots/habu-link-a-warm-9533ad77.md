---
title: Link a warm build without re-importing the kernel
status: open
priority: 2
issue-type: task
created-at: "2026-12-24T06:25:26.591450+01:00"
---

Problem: an unchanged build links the whole start-up and the kernel's builder again for a 105 KB program, about 780 of its 925 million instructions before the program's first file: it imports every cached part, re-hashing its seal with sha256, checking its header and publishing its code. tools/check.f also compiles its closure from source in every process (81 ms, 93.5% compiling), and every verifier child compiles check-verify-child.f (15 ms vs 4 ms bare). Acceptance: a design (Fable) and its lanes: a warm build, a check.f run and a verifier child each pay for the kernel and their own tool once per engine, not per process; warm = cold. Depends: none. Claim: unassigned.
