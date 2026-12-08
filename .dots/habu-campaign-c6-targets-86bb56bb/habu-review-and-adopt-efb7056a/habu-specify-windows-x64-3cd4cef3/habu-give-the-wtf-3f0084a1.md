---
title: Give the WTF-8 converters their own package
status: closed
priority: 2
issue-type: task
created-at: "2026-12-02T14:27:02.865853+01:00"
closed-at: "2026-12-08T10:02:41.097869+01:00"
close-reason: "stale: no longer applies"
---

Problem: the WTF-8 to UTF-16 converters (>WIDE-CAP, WIDE> and kin) are public words of OS-FILE in os-file/windows.f, but converting text is not a file operation, and OS-PROCESS's Windows form calls them. Acceptance: one Windows-only package named for the conversion holds them; os-file/windows.f and os-process/windows.f require it; OS-FILE exports no converter. Depends: none.
