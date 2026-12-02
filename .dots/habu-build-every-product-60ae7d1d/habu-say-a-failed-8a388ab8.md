---
title: Say a failed build-time read without a row
status: open
priority: 2
issue-type: task
created-at: "2026-12-02T21:02:00.659621+01:00"
---

Problem: src/lib/os-file/posix.f:300-301 gets an errno's text through the strerror_r row, a target word, so a build-time read that fails in a cross-build reports E-TARGET-WORD instead of its errno (inferred from 479ea455's message, not reproduced). Acceptance: a cross-build whose top level reads a missing file rejects it with the errno's text. Depends: none. Claim: unassigned.
