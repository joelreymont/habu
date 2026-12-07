---
title: "Reject undefine of a sealed package's word"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T18:59:38.008422+01:00"
---

Problem: `undefine STR:LEN` in a program loads and retires the word for the rest of the load, though `package STR` in the same program is E-SEALED-PACKAGE: a sealed package does not change. The engine's own startup does it in src/core/generated-declaration-protection.f (habu-make-the-declaration-33b97442). Acceptance: undefine of a sealed package's word is E-SEALED-PACKAGE at the name, in the load and under --verify-only; undefine of a global word and of a program's own package word works as docs/forth.md says. Depends: habu-make-the-declaration-33b97442. Claim: unassigned.
