---
title: Discover loads past a word named like a loader
status: open
priority: 2
issue-type: task
created-at: "2026-12-21T11:21:10.942730+01:00"
---

Problem: check.f --verify-only rejects Zen with E-LOADER-FORM (src/habu/verify-source.f:880) at zen/src/native-document-cite.f:51, a call of Zen's own word REQUIRED inside a quotation, which names fold to the loader word required; the real load runs it. Acceptance: verify-only discovery agrees with the load on such a word, with a test. Depends: none. Claim: jerry, lane jb-verifyreq.
