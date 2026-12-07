---
title: "Take a stored row's signature only from a ( token"
status: open
priority: 2
issue-type: task
created-at: "2026-11-15T22:31:34.791101+01:00"
---

Problem: `defer` reads `(option)` as the signature `option`, while `:` reads it as a word, so one token has two readings:

- `defer T6 (option)` is E-BAD-STORED-SIGNATURE, "give `option` 1 type argument"; `defer T9 (n--n)` is the same code at `n--n`.
- `: T8 (option) ;` is E-UNDEFINED at `(option)`.
- `defer T10 foo` is E-MISSING-SIGNATURE (raised at src/habu/interpreter.f:1749), the right record for T6 and T9 too.

Acceptance: a stored signature opens only at a `(` token, as it does for `:`, in every definer that stores one; T6 and T9 are E-MISSING-SIGNATURE at `defer`, in the load and in tools/check.f; test/signature-nesting.f:479-480 (`defer SN-ARD (option)`), which pins E-BAD-STORED-SIGNATURE, pins that.

Depends: none. Claim: unassigned.
