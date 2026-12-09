---
title: Time the star form against the corpus
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T11:51:06.661632+01:00"
---

Problem: e29c3fe4 writes a star of source unions as `tK.*` for exactly tK's columns, which changed 95 Zen corpus statements (alias renumbering besides); their run time against the earlier form was not measured. Acceptance: no Zen corpus statement slower with e29c3fe4 than without it (the corpus timing on a quiet host). Depends: none. Claim: unassigned.
