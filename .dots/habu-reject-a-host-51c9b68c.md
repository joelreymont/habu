---
title: Reject a host name a compiler name shadows
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T13:10:59.819211+01:00"
---

Problem: store.f CHECK-SQL (src/lib/sparql/store.f:722) rejects a $-digit in host SQL but no identifier spelled as a name the compiler writes (a CTE such as t3); EMIT's CTE scan then counts a host mention as a read and PostgreSQL may resolve the host's name to the compiler's CTE (inferred from the code, not reproduced). Acceptance: a reproducer shows what a store whose host SQL names a compiler-shaped identifier does today; if the statement can read the wrong relation, the store read rejects such a name with a Rust-style message, tested. Depends: none.
