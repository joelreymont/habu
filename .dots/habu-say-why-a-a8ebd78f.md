---
title: Say why a local cannot hold an open layout
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T18:35:04.863866+01:00"
---

Problem: a capture of a value whose width is not yet known is rejected without the reason: with `STRUCTURE rvbox<a> FIELD v a ;STRUCTURE`, `: X ( rvbox<a> -- ) {: x:rvbox<a> :} ;` is E-MISMATCH "`:}` takes rvbox<a>; the stack holds rvbox<a>", so expected and found are the same. `{: x :}` is E-MISMATCH too. Nothing says that a local needs a value of known width and that `a` leaves it open. Acceptance: the rejection says that, and its help names a form that loads; or the capture is admitted; either is a case of test/diag-position-test.f, for the annotated and the plain local. Depends: none. Claim: unassigned.
