---
title: Trail the scope a RECURSE instance gives a shared variable
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T10:57:37.856598+01:00"
---

Problem: a RECURSE instance takes the signature's own block variables (OWNB-SHARE in src/core/checker.f), and E-INST-FROM's EN-VAR branch then sets the scope its record states with NSCOPE-SET: that overwrites a scope the body gave the live variable (a later stated scope replaces an NS-KEPT) and bypasses the trail, so a trial undone around the call keeps it. Acceptance: on a shared variable the record's scope joins through the trail (NSCOPE-RAISE-TO); a fresh variable takes it as today; test/xt-effect-test.f and test/diag-position-test.f pass, and any program whose answer the change moves is a test. Depends: none. Claim: unassigned.
