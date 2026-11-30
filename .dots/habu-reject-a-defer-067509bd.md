---
title: Reject a defer declared over scoped storage
status: open
priority: 2
issue-type: task
created-at: "2026-11-30T12:55:34.702670+01:00"
---

Problem: `defer D ( init<p,n> -- )` is accepted, but IS-APPLY (src/core/checker.f:24239) rejects installing any callable whose type names a scope, so nothing can ever be installed into it; TYPED-VARIABLE of the same type is rejected where it is declared (E-BAD-STORAGE). The MD-SCOPE-STORE sites at checker.f:4539 and :6151 may be unreachable. Acceptance: a defer whose effect names a scoped family is rejected at its declaration, test/c2-init-schema.f pins that rejection, and each MD-SCOPE-STORE site no source reaches is deleted. Depends: none.
