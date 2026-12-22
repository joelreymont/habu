---
title: "Run the Windows engine's rows in a test"
status: open
priority: 2
issue-type: task
created-at: "2026-12-22T17:42:56.249359+01:00"
---

Problem: no test executes Windows x86-64 code: the Windows engine's rows (errno-cell's, the new strerror-r's) are only cross-built and hand-decoded (cross-build fold D, 2026-12-22), so a wrong row ships unseen. pulsar runs Windows beside its WSL x86-64 suite. Acceptance: a test cross-builds a Windows program that calls the Windows rows a Habu program reaches (errno-cell, strerror-r at least), runs it on a Windows host when the suite runs on one (pulsar, through WSL interop) and checks its output; on a host with no Windows it states it was not run. Depends: none. Claim: unassigned.
