---
title: Find why three fs-test checks fail on Windows
status: closed
priority: 2
issue-type: task
created-at: "2026-12-19T22:27:31.436408+01:00"
closed-at: "2026-12-19T22:41:53.878709+01:00"
close-reason: "F12, F22 and PATH-CAP-EDGE's tree now run on POSIX only; F22 on Windows pins FS:EXECUTABLE? as existence, written in fs.f and docs/forth.md"
---

Problem: at Habu master 27466037, fs-test on PULSAR (hb.exe cross-built with --engine --target windows-x86-64, run from a directory holding AGENTS.md and bin/hb) fails three checks: F12, the OS path-cap ACCESS check; F22, 'AGENTS.md FS:EXECUTABLE?' answers true; FS-TEST-PATH-CAP-EDGE throws E-FS-IO making its '/./././...' path (stuart's winposix lane, 2026-12-19, logs /tmp/stuart-fswin/logs). Acceptance: for each, whether the check is POSIX-only or src/lib/os-file/windows.f is wrong, decided from Habu's docs, and fixed at that cause; fs-test passing on Windows.

Cause (stuart-fswin hunt, 2026-12-19, at master 27466037): all three checks state POSIX rules that Habu's documented Windows design leaves out; os-file/windows.f is right. F12 (fs-test.f:438) and FS-TEST-PATH-CAP-EDGE (:621-643) take a path of PATH-CAP bytes, but on Windows PATH-CAP (98298) bounds bytes at 3 per UTF-16 unit (src/os/windows/target.f:15-17), so a path of that many ASCII bytes exceeds the 32766-unit limit and Habu's own conversion answers ENAMETOOLONG (rows.f:534-561, windows.f:242); the OS cap there depends on the cwd and the spelling, so no byte-exact cap check holds. F22 (:454) expects AGENTS.md not executable, but Windows has no execute bit and FS:EXECUTABLE? is existence there (rows.f:660-661, process-env.f:397-398), stated only in code comments.

Settled (stuart, 2026-12-19, long-term rule): those three checks run on POSIX only, the over-cap rejections stay on every target, F22 on Windows asserts AGENTS.md executable to pin FS:EXECUTABLE?'s Windows meaning, and that meaning is written beside FS:EXECUTABLE? in fs.f and in docs/forth.md's Files section.
