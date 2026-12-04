---
title: Check a file for a target other than the host
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T15:08:27.836342+01:00"
---

Problem: tools/check.f checks a file only for the host target, so Windows-only code (src/lib/os-file/windows.f) answers E-SEALED-PACKAGE on spark and is checked only by a windows-x86-64 build (wtE5). Acceptance: check.f takes a target and checks windows.f for windows-x86-64 on spark with rc 0, reporting a planted type error there. Depends: none. Claim: unassigned.
