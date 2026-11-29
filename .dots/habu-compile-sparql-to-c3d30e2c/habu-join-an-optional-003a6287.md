---
title: Join an OPTIONAL union by one arm per table
status: closed
priority: 2
issue-type: task
created-at: "2026-11-29T15:44:19.779912+01:00"
closed-at: "2026-11-29T16:47:35.372165+01:00"
---

Problem: src/lib/sparql/emit.f BY-BRANCH builds, keeps and writes one arm and alias per branch, where DISTRIBUTE writes one per FROM item: `SELECT * WHERE{?s<urn:seed>?x OPTIONAL{?s?p?o}}` over 400 sources of one table is rejected at the 512-read limit, its statement 204 B per source. Acceptance: that query compiles within 1 MiB at 400 sources; answers unchanged on sparql-test.f and w3c-test.f. Depends: none.
