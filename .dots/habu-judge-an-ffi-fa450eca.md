---
title: "Judge an FFI library's scope by its section"
status: open
priority: 2
issue-type: task
created-at: "2026-12-02T16:44:41.244710+01:00"
---

Problem: src/lib/ffi-abi.f CHECK-SCOPE (:1937) compares the current wordlist with the one LIBRARY recorded, but a package whose LIBRARY sits in its public section accepts a FUNCTION: in a following private section with no LIBRARY of its own, while the same file with any definition (a constant) before that FUNCTION: is rejected E-FFI-LIBRARY ('the library selected last belongs to another package section'). Reproducers /tmp/jerry-kai/ffil/r.f (accepted, linux-aarch64) and /tmp/jerry-kai/ffil/c2.f (rejected, windows-x86-64). Acceptance: one rule, the documented one (ffi-abi.f:897-902: a selection belongs to the package section that states it), decides both files the same way on every target, and every file in src, tools and test builds under it. Depends: none. Claim: unassigned.
