---
title: "Add UNICODE:SIMPLE-UPPER, SIMPLE-LOWER, SIMPLE-CASE="
status: closed
priority: 2
issue-type: task
created-at: "2026-12-03T12:47:40.072980+01:00"
closed-at: "2026-12-03T17:04:06.380064+01:00"
---

Problem: .NET's ToUpperInvariant, ToLowerInvariant and OrdinalIgnoreCase use Unicode's simple (one-to-one) case mappings; UNICODE:LOWER and CASEFOLD= are full mappings (ß equals SS) (swai Domain.fs:706, Report.fs:83, Engine.fs:70). Acceptance: UNICODE:SIMPLE-UPPER and SIMPLE-LOWER ( str ^VEC:vector<u8> -- ) and SIMPLE-CASE= ( str str -- bool ) in src/lib/unicode.f from its pinned data; tests show ß unchanged and the Kelvin sign. Depends: none. Claim: unassigned.
