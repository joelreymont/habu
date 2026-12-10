---
title: Split src/lib/net/model-test.f into one file per package
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T22:19:51.019587+01:00"
---

Problem: src/lib/net/model-test.f defines 3 packages. Acceptance: one file per package, each package's words and their callers unchanged, no behaviour change (the suite passes before and after), its entry leaves the package test's list. Depends: habu-fail-the-suite-3ef51319. Claim: unassigned.
