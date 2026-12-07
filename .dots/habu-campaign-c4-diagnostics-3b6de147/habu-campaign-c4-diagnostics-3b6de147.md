---
title: "Campaign C4: diagnostics that name the fix"
status: open
priority: 1
issue-type: task
created-at: "2026-09-16T13:54:06.636339+03:00"
---

Goal: under `--load`, tools/check.f (prose and `--json-errors`) and `--all-errors`, every rejection prints exactly one diagnostic that tells the reader how to fix the program (the code and message, the place, the source line with its mark, what was expected and found, and a specific help), and none ends in a bare code, a duplicate or silence. Depends: none. Claim: unassigned.
