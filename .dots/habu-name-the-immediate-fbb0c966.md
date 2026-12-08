---
title: Name the immediate a does> clause may not run
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T00:37:23.387727+01:00"
---

Problem: `: V ( -- ) 0 EFFECT:LOCAL@ ; immediate  : MK ( -- ) create 0 , does> ( -- ) drop V ;` is E-UNDEFINED '`does>` is a keyword, not a word' at does>; the clause without V loads. Acceptance: it is E-UNMODELED-IMMEDIATE at V, as in a colon body, in the load and the check; a test. Depends: none. Claim: unassigned.
