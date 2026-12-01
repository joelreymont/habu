---
title: Delete the uncalled DIFF package
status: open
priority: 2
issue-type: task
created-at: "2026-12-01T10:13:39.535499+01:00"
---

Problem: src/lib/diff.f (DIFF, PATCH, MERGE) is loaded only by its own test; no Habu tool and no consumer (zen, tender, maki, SAP, kai, dots, kiba, zzusage, niwa) requires it, and its BISECT (:325) is reached by no case. Uncalled public words are deleted. Acceptance: diff.f, diff-test.f and their suite line and doc mentions are gone; the suite passes. Depends: none.
