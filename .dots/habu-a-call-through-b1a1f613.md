---
title: "Reject a parses: declaration that names a defer or a primitive"
status: open
priority: 2
issue-type: task
created-at: "2026-11-10T16:39:14.001751+02:00"
---

Problem: a `parses:` declaration that names a defer or a primitive is accepted and does nothing under `tools/check.f -- --verify-only`.

- `defer D ( -- parses )`, `parses: D 1`, then, once D is set, `D foo` at top level: W-CHECK-STOPPED at `D`, "a deferred word may read any of it", so nothing after it is checked.
- `parses: parse-name 3`, then `parse-name bar drop` at top level: the check says no `parses:` declaration states what `parse-name` reads.

docs/forth-card.md section 3 tells the reader to state what a top-level word that parses or is a `defer` reads, so an agent that follows it gets a stop it cannot lift. The declaration is judged in CHECKER-PARSES-DECL (src/core/check-walk.f:3061; E-PARSES-DECL is written at :3011) and used in src/habu/verify-source.f RECORD-PARSES (:3300), TOP-PARSER (:3362) and TOP-OPAQUE (:3229).

Acceptance: a declaration the check cannot use is E-PARSES-DECL at the name it gives, in the load and the check, and its help says to call the word from a definition; docs/forth-card.md and docs/forth.md ("Bad target, no source-reading behavior") say the same; a test holds the defer and the primitive.

Depends: none. Claim: unassigned.
