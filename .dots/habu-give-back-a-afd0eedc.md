---
title: "Give back a binding's replaced spread"
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T07:07:05.556344+01:00"
---

Problem: KEEP-SPREADS (src/lib/sparql/emit-fold.f) gives each scope binding a COPY-SPREAD copy in SYNTAX-AL, which lasts the compile; COPY-BINDING then shares that copy with a fence's binding (MEET-AT) and r's (CLOSE-FENCE), and CLOSE-FENCE's +LATERAL-SELECT re-spreads r's binding through SET-COLUMN, so the copy is never read again: 113 of 114 replaced spreads at 120 sibling OPTIONALs on wide-store (about 39 KB; lane giveb, /tmp/carl-giveb). Nothing states which holder owns a copy, so none may reuse or give it back. Acceptance: a spread copy has a stated owner, and one its owner replaces is reused or given back; statements identical; no peak rises and the 120-sibling peak drops. Depends: none.
