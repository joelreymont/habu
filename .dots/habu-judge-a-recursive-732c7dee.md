---
title: "Judge a recursive call's quotation inside a record"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T00:52:37.207898+01:00"
---

Problem: a definition that recurses with a quotation inside a record or an enum, and keeps that input in another arm, is accepted, so a quotation that parses runs out of a cell typed [ -- ]: with TYPED-VARIABLE KV [ -- ] and STRUCTURE box<a> FIELD v a ;STRUCTURE, the definition : B ( box<[ -- ]> n -- ) 0= IF drop [: parse-name type ;] BOX:MAKE 1 RECURSE ELSE BOX:UNMAKE KV ! THEN ; loads, and after it runs, KV @ execute reads the next word of the source. With the keeping arm first it is rejected. ROW-HOLDS-BLOCK? (src/core/checker.f) looks at a row's own quotations only, not at those in a family's arguments. Acceptance: it is E-MISMATCH in either order, also where B returns the record and where an ENUM holds the quotation; a recursive definition that only runs the record's quotation loads. Depends: none. Claim: unassigned.
