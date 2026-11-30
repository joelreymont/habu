---
title: Give a Windows program its arguments
status: open
priority: 2
issue-type: task
created-at: "2026-11-30T10:16:58.889121+01:00"
---

Problem: a windows-x86-64 program starts with ARGC, ARGV and ENVP zero, so it sees no arguments or environment. Acceptance: a Windows program reads the arguments and environment it was started with, as its linux-x86-64 build does. Depends: the Windows kernel dot.
