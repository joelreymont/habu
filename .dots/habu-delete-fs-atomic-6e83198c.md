---
title: "Delete FS:ATOMIC-CLEAN-TEMP"
status: open
priority: 2
issue-type: task
created-at: "2026-12-16T12:50:04.285472+01:00"
---

Problem: FS:ATOMIC-CLEAN-TEMP (src/lib/fs-mutate.f) is a public word no program or test calls (found while designing dot habu-name-an-atomic-2ef88217; rg -i --no-ignore over ~/Work). Acceptance: deleted with anything only it uses, after one more search of every repository that loads Habu; stage 3 = stage 4; the fs-mutate tests pass. Depends: none.
