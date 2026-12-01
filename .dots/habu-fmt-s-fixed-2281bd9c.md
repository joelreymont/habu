---
title: "FMT's fixed places reject what they cannot write"
status: open
priority: 2
issue-type: task
created-at: "2026-12-01T10:43:08.829752+01:00"
---

Problem: FMT's fixed-point writer SB-FIX (src/lib/fmt.f) writes wrong text for places outside its range: 0.0 20 FMT:F.N prints 0. and 1234.5 -2 FMT:F.N prints 12; SB-SCI checks its places, SB-FIX does not. Its POW10 chain (FL-EXP-MAX, FL-SCALE-CHUNK, FL-CLAMP-EXP, FL-SCALE-UP, FL-SCALE-DOWN, FL-SCALE-F, POW10) serves only SB-FIX; with the places checked, POW10+ alone serves it. Found by the review of the float-reading lane. Acceptance: places outside the range SB-FIX can write are rejected as SB-SCI rejects them, the two cases above as tests, and the chain cut to POW10+. Depends: none. Claim: unassigned.
