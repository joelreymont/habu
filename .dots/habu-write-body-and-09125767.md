---
title: Write body and tree pages in runs
status: open
priority: 2
issue-type: task
created-at: "2026-12-22T15:59:21.228030+01:00"
---

Problem (carl, Zen import): db.f writes one lseek and write per 512-byte page; writing contiguous pages in runs saves up to ~160 s of a full import (/tmp/carl-habu-speed.md item 3), checksums staying. Acceptance: contiguous pages written in one call, durability and failure recovery unchanged, measured on carl's rig. Depends: the mapped spill's landing. Claim: unassigned.
