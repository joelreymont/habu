---
title: Stamp the pointer-record restriction walk
status: open
priority: 2
issue-type: task
created-at: "2026-12-15T09:01:32.422123+01:00"
---

Problem: PTR-RECORD-RESTRICT* (src/core/checker.f, find by name) walks a term with no per-walk stamps, the same shape that made NO-SCOPE?* and NLINEAR-SPREAD* exponential on shared parts (fixed in e7f62aa2); it did not show in the reproducer's profile. Reproducer: /tmp/jerry-bugs/sth2-repro/rv*.f shape (STRUCTURE rvsp<a,b> FIELD x ^a FIELD y ^b ;STRUCTURE, defer RV-SP2 ( a -- ^rvsp<a,a> ), defer RV-BOX ( a -- a ^a ), : RV-GO 0 RV-SP2 ...n times... RV-BOX ! ;), measured in /tmp/jb-spread. Acceptance: a reproducer that reaches it with a shared argument shows whether it is exponential; if so it visits each param or quotation once per walk (TWALK-PASSED?/TWALK-PASS), with a test; every verdict and message unchanged on the 9351 programs; the nine suites pass. Depends: none.
