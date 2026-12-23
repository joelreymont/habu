---
title: Check a Windows object name keeps its drive
status: open
priority: 2
issue-type: task
created-at: "2026-12-23T08:24:15.184854+01:00"
---

Problem: OBJECT$ (src/habu/linker.f) names an object from PATH-ROOT-NAME's root and rest; on Windows a path with no drive gives root empty, so /C/x would share C:/x's object if CANON$ can leave a Windows path without a drive. Unverified. Acceptance: shown that CANON$ always gives a Windows path a drive or UNC root, or the clash fixed with a test. Depends: none. Claim: unassigned.
