---
title: "Check a program that defines a loader word's name"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-08T08:03:01.728539+01:00"
closed-at: "2027-01-01T21:18:04.809718+01:00"
---

Problem: `package KEVP : REQUIRED ( n str str -- n ) 2drop ; : USE ( -- n ) 5 s" a" s" b" REQUIRED ; ;package` loads, but `tools/check.f --verify-only` rejects it E-LOADER-FORM ("loader word used after the file defined its name") at USE's `REQUIRED`: the check's discovery walk (src/habu/verify-source.f QUIET-USE, SHADOWED) and the LSP's (tools/source-discovery.f SD-SHADOW, SD-CHECK-USE) stop at every use of a loader name the file defined, though name lookup gives the package its own word. Tender's tenderd/platforms/tetratech.f (:112) and test/tenderd/comparing-test.f (:94) and seven files that require them verify nothing. Both walks are being replaced by the load itself, `hb --check` (docs/design.md "Machinery being replaced"), so neither is patched; this is a case for the replacement. Acceptance: under `hb --check` the program above and Tender's tetratech.f get the load's verdict, and a loader name the program redefines is followed as the load follows it; a test holds the program. Depends: none. Claim: unassigned.
