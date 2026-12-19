---
title: Make a blank link name as Linux does on Windows
status: open
priority: 2
issue-type: task
created-at: "2026-12-19T23:17:57.989362+01:00"
---

On Windows, OS-FILE:SYMLINK with a link name of 3 or 255 spaces answers ENOENT; Linux makes the link (probe in a fresh folder, 2026-12-19: SYMLINK("x", 3 or 255 spaces) is rc 0 on Linux and -1 errno 2 on PULSAR; 0 spaces is ENOENT on both, 256 is ENAMETOOLONG on both; other counts are not observed). Inferred cause, not observed: os-file/windows.f >VERBATIM keeps a blank path unprefixed because GetFullPathNameW refuses it, so CreateSymbolicLinkW gets it without `\\?\`, where Win32 path rules apply; which rule refuses it is not observed. Acceptance: a blank link name answers what Linux answers, or its comment says why Windows cannot, with a test in os-file/windows-test.f on PULSAR.
