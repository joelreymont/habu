---
title: "State the path of a staged sibling's FS failure"
status: open
priority: 2
issue-type: task
created-at: "2026-12-12T13:07:00.324845+01:00"
---

Problem: RESERVE-IN (RESERVE-SIBLING, STAGE-CACHED), ATOMIC-UNLINK (ATOMIC-WRITE's sibling unlink after a taken claim) and SLOT-PUBLISH's RENAME-NOREPLACE and unlinkat (CREATE-FILES) still throw E-FS-IO with no stated text, because the staged sibling's full path is not at hand where they fail; and STAGED-SYNC's failed stat throws E-FS-IO where E-FS-STAT fits (found by Maki's lane fserr after 6d26941f, which states path and reason for the other FS path failures). Acceptance: each states 'cannot VERB `PATH`: <host reason>' as the others do, held by fs-mutate-test. Depends: none. Claim: unassigned.
