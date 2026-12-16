---
title: Test that a dictionary rollback moves its change counter
status: open
priority: 2
issue-type: task
created-at: "2026-12-16T20:11:34.184394+01:00"
---

Problem: NS-INDEX (src/core/checker.f) and PKG-AUTH:LIVE (src/habu/xref.f, since 9ac820da) keep answers keyed on DICT-CHANGES-CELL (src/habu/layout.f), which every NDICT lowering, namespace-private and replay-private must add one to (arm64 src/habu/habu1.f LCOUNT, habu2.f; x86-64 src/habu/kernel-x64.f OCC-COUNT); no test checks it, so a kernel change that dropped a bump would leave both stale only after a rollback and re-append. Acceptance: a suite case that lowers NDICT, opens a package's private section and replays one, and checks the counter rose each time, failing on a throwaway kernel whose lowering does not bump it; runs on every target the suite runs on. Depends: none.
