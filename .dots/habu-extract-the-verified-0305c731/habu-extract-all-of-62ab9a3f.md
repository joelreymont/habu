---
title: Extract all of DB from proofs
status: open
priority: 2
issue-type: task
created-at: "2026-12-22T15:23:00.181600+01:00"
---

Problem: 1,183 of db.f's 5,311 lines are generated, the rest hand-written, and the end-to-end same-build refinement is open (lean-habu-complete-the-end-02242a2f, jerry's). Acceptance: db.f's behaviour comes from verified extraction with the end-to-end storage refinement proved on one exact build, hot paths no slower. Depends: the verified extractor. Claim: agent=jerry.
