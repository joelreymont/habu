---
title: Reject an undefined word under --verify-only
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T12:45:00.022385+01:00"
---

Problem: tools/check.f --verify-only answered rc 0 for H1's src/lib/pg-test.f (Habu e70f4b91) against ef87a1e7's src/lib/pg.f, which lacks PG:WITH-PIPELINE, PG:statement, PG:parameter and PG:origin that the file calls, while loading the file rejects it (E-MATCH-UNKNOWN-FAMILY at MATCH PG:origin); a static check that passes code the load rejects lets an undefined word through. Acceptance: --verify-only rejects that file at the first undefined name, as the load does; a test holds it. Depends: none. Claim: unassigned.
