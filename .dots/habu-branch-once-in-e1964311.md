---
title: "Branch once in a copied CALLEE's cached path"
status: open
priority: 2
issue-type: task
created-at: "2026-12-22T17:33:07.201341+01:00"
---

Problem: the copied CALLEE's cached path in CALL-k emits b.eq #8; b #12 where one b.ne does (RCA 2026-12-22, a5ef2609 dump of CALL-0), one wasted branch on every FFI call. Acceptance: the copied code branches once; code-dump of CALL-0 shows it; corpus 0 differences. Depends: habu-copy-ffi-calls-66406eb5. Claim: unassigned.
