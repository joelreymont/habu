---
title: Write equal walks with a rest once
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T18:53:45.525119+01:00"
blocks:
  - habu-walk-the-pairs-582ec1ee
---

Problem: two equal walks of one statement are written and run twice where the walk has a rest (src/lib/sparql/emit-walk.f SHAREABLE?): Tender's whole-project query (Zen corpus tender-now.jsonl line 2) runs one zen:has+ walk of 3,931 pairs twice, 40 ms against 30 written once. Acceptance: equal walks that read no outer binding are written once, with or without a rest; answers unchanged and no Zen corpus query slower. Depends: 582ec1ee.
