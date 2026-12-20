---
title: "State the reason of FS's temp and current-directory rejections"
status: open
priority: 2
issue-type: task
created-at: "2026-12-20T14:50:16.519237+01:00"
---

Problem (FS package review, 2026-12-20): FS:TEMP-DIR, FS:CURRENT-DIR, FS:MKTEMP-DIR and FS:MKTEMP reject through a REJECTION record with no REASON text (src/lib/fs-mutate.f HELP-THROW from TMPDIR-CHECK, HOST-TEMP-REJECT, CWD-REJECT, around :1310-1380): with TMPDIR naming no directory, MKTEMP-DIR throws E-FS-DIR with REASON:TEXT$ empty. FS:ATOMIC-WRITE's restatement in ATOMIC-IN-DIR (:941-945) drops the cause's text when the cause is 0 (TOOK-NONE/PAST from ATOMIC-WRITE-FD never reach its callers). Rethrows after cleanup (STAGE-CACHED, GROUP-PUBLISH, RENAME-FAIL) may lose their text when STAGE-DROP's own catch fails (unproven). Acceptance: each states what happened as REASON:TEXT$ (the restatement keeps its cause's text), with tests where a test can provoke it; then the fs.f header alone says every E-FS- throw of a public word of package FS states its reason. Depends: the FS package reasons commit (mrtlwszo) landing. Claim: unassigned.
