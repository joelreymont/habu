---
title: "Let a direct call drop a joined reader's output"
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T20:27:36.281887+01:00"
---

Problem: a direct call whose quotation output is joined with one of the word's own quotations and is then only dropped or run is rejected at THEN with E-LOCAL-ESCAPE, though no local reader escapes (reproducers /tmp/rv-forall/r6/k/jd-d.f, je-d.f; the RECURSE twins jd-r.f, je-r.f are accepted): the call ties the word's own block to the input's scope through the joined output. Acceptance: jd-d.f and je-d.f are accepted, every program that lets a reader escape still rejected. Depends: none. Claim: unassigned.
