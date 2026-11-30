---
title: Carry unpaired surrogates through Windows arguments
status: open
priority: 2
issue-type: task
created-at: "2026-11-30T16:02:54.099804+01:00"
---

Problem: src/os/windows-x86-64/boot.f:181 TO-UTF8, turns an unpaired surrogate in an argument or environment string into U+FFFD, so two names that differ there become one and a program cannot name a file it was given. Acceptance: arguments and environment strings reach a program as WTF-8 that converts back to the same UTF-16. Depends: habu-give-windows-programs-c3c234e7. Claim: unassigned.
