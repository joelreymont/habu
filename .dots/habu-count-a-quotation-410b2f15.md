---
title: "Count a quotation that fills a field's type parameter as kept"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T01:25:25.075568+01:00"
---

Problem: `TYPED-VARIABLE KV [ -- ]  STRUCTURE eat<a> FIELD f [ a -- ] ;STRUCTURE  : K ( eat<[ -- ]> -- ) EAT:UNMAKE [: parse-name type ;] swap execute ;  : G ( -- ) [: KV ! ;] EAT:MAKE K ;  : USE ( -- ) KV @ execute ;  G  USE eaten-by-use` (/tmp/jerry-rvrbx/h1.f) loads with rc 0 and USE parses: the parsing quotation G's field stores is kept in KV though KV's type states no parses. Written as `[ [ -- ] -- ]` (h2.f) it is rejected at execute. Acceptance: h1 is rejected where the quotation is kept, by load and check alike; h2 keeps its answer. Depends: none. Claim: unassigned.
