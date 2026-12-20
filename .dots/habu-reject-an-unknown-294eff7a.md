---
title: Reject an unknown signature type in check.f as hb-build does
status: open
priority: 2
issue-type: task
created-at: "2026-12-20T21:45:18.985895+01:00"
---

Problem: Maki lane fc2a (2026-12-20) wrote a definition in package FEATURE whose stack comment named the type `length` unqualified (LENGTH:length is the type; FEATURE does not use LENGTH). tools/check.f --all-errors --verify-only on the file answered 0 errors, and the image build (Maki's bt.sh hb-build on Habu d461154f) then rejected the same text with E-UNKNOWN-SIGNATURE-TYPE. The checker and the compiler disagree on which signature types resolve. Reproducer to confirm: a file in a package that does not use LENGTH defining `: W ( length -- ) drop ;`, run through check.f, then compiled. Acceptance: check.f rejects every signature type the compiler rejects, with the same code; a test of the unqualified-type case. Depends: none. Claim: unassigned.
