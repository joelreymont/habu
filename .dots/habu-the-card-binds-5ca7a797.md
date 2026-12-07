---
title: "Name result, not res, in the card and forth.md"
status: open
priority: 2
issue-type: task
created-at: "2026-11-10T14:47:35.869675+02:00"
---

Problem: docs/forth-card.md:205 and docs/forth.md:560 show a local annotated `{: r:res<n,n> :}`, but no family is called `res`, so the example is E-UNKNOWN-SIGNATURE-TYPE. The family is `result`: `require src/lib/adt/result.f  : F ( result<n,n> -- ) {: r:result<n,n> :} ;` loads. The sentence in docs/forth.md goes on with `opt<…>`, to be checked the same way against src/lib/adt/option.f. Acceptance: every family these two passages name exists, and each example loads as written after the `require` it needs. Depends: none. Claim: unassigned.
