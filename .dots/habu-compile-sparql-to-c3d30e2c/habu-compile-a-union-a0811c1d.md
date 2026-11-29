---
title: Compile a union read whole without keeping its branches
status: open
priority: 2
issue-type: task
created-at: "2026-11-29T17:31:57.753745+01:00"
blocks:
  - habu-write-an-optional-8828dcef
---

Problem: src/lib/sparql/emit.f BRANCHES keeps every branch of a union as a full relation until the union's text is written: 688 B of records in region blocks for about 62 B of text per branch, 308 KB at 400 sources, for a union whose branches nothing reads after its text. Acceptance: such a union's branches are freed or reused once its text holds them; the peak of SELECT * WHERE{?s?p?o} over 400 sources falls; statements unchanged. Depends: habu-write-an-optional-8828dcef.
