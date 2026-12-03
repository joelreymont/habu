---
title: Reject a stray top-level ; in check.f
status: open
priority: 2
issue-type: task
created-at: "2026-12-03T19:29:04.839029+01:00"
---

Problem: tools/check.f --verify-only answers rc 0 with no record for a file whose top level holds a ';' with no definition open (reproducer: package CKGAP4, public, ': USE ( -- n ) 1 2 + ;', then '   3 4 + ;', ';package'), while loading the file rejects it with E-NO-DEFINITION at that ';'. A swai lane's deleted ': TOP' line passed the check this way. Acceptance: check.f --verify-only rejects the reproducer with the loader's E-NO-DEFINITION record and rc 70, and every rejection the loader gives a file's top level, the check gives too. Depends: none. Claim: unassigned.
