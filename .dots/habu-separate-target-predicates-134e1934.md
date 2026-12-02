---
title: Separate target predicates by OS and arch
status: open
priority: 2
issue-type: task
created-at: "2026-12-02T13:21:24.205246+01:00"
---

Problem: target tests mix OS and chip (HB-TARGET-LINUX-ARM64?, HB-TARGET-LINUX-X86-64?, HB-TARGET$); Joel 2026-12-02 asked for separated architectures and target OSes. Design /tmp/jerry-kai/archos-design.md §6 L1-L7. Joel approved (2026-12-02): remove HB-TARGET-LINUX-ARM64?, HB-TARGET-LINUX-X86-64? and HB-TARGET$; add HB-TARGET-ARM64?, HB-TARGET-OS$, HB-TARGET-ARCH$. Acceptance: L1-L7 landed; no pair predicate or HB-TARGET$ remains in src, tools, test or docs. Depends: none. Claim: unassigned.
