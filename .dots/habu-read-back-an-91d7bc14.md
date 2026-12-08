---
title: "Read back an inferred quotation's facts text"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T00:37:23.367604+01:00"
---

Problem: `: MAIN ( -- ) ." x" ;  : Q [: MAIN ;] ;` ends hb-build with 70 and `the facts text written for q reads back as another effect: ( -- [ A -- A | B -- B ] ) inferred A inferred B`; with Q's signature stated, or with the quoted word not the program's entry, it builds. Acceptance: it builds; a test. Depends: none. Claim: unassigned.
