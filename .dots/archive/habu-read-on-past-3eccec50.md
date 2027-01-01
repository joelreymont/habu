---
title: Read on past every rejected definition in a check
status: closed
priority: 2
issue-type: task
created-at: "2027-01-01T20:52:42.854661+01:00"
closed-at: "2027-01-01T21:18:47.294451+01:00"
---

Problem: docs/architecture.md says a check reads on past a rejected definition, and it does only past one the checker rejects at its end. A definition rejected earlier ends the file, and only E-CHECK-REJECTED follows, so the errors after it stay unseen: E-LITERAL-RANGE (: A ( -- n ) 99999999999999999999999 ;), E-DUPLICATE-DEFINITION, a reserved name (: if ( -- ) ;), E-DOES-TWICE, E-UNMODELED-IMMEDIATE (include inside a definition), a three-part name, a malformed VALUE-RECORD. Each followed by : B ( -- ) nosuch ; reports one error of two. Acceptance: each reports both, once, at their places, and a plain load is unchanged; the cases dropped for this from test/diag-position-test.f, test/load-reject-diag-test.f (one check over every TRUSTED: body) and test/structure-decl-suite.f come back. Depends: none. Claim: unassigned.
