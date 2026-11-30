---
title: "Place FFI rejections at the program's line"
status: open
priority: 2
issue-type: task
created-at: "2026-11-30T17:14:40.348756+01:00"
---

Problem: a FUNCTION: declaration rejected while tools/hb-build.f builds a program (src/lib/ffi-abi.f rejections, e.g. PROCESS-SYMBOLS followed by FUNCTION: on windows-x86-64) reports its place inside the build's evaluated line, not at the program's file, line and column, so the diagnostic does not show the source line to fix. Seen in lane 2's test/compiler/windows-x86-64-build.f rejection cases. Acceptance: the rejection under hb-build names the program's file:line:col and shows that source line, as the same rejection does when the program is loaded directly. Depends: none.
