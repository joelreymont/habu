---
title: "Count only cross-file fmovs in code-dump-arm64's call test"
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T14:22:36.950268+01:00"
---

Problem: test/code-dump-arm64.f near :150-155 asserts n fmovs, one for each float cell a call takes or gives back, but counts every fmov, d-to-d moves included, so a correct change can fail it or a wrong one pass (found by tim's float-call design). Acceptance: the test counts only moves between register files, and states so. Depends: none.
