---
title: Resolve a type var once, as a row is
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T19:30:48.825049+01:00"
---

Problem: CHECK:T-RES (src/core/checker.f) has the shape R-RES had before zzysroxw: TV@ goes through TVT, TV-READY and TV-ENSURE at every read, and a one-link chain pays for the walk. In a cold engine build after zzysroxw, TV-NEXT? (3658 samples), TV@ (475), TVT/TV-READY/TV-ENSURE (683) and ISVAR (1059) are 4.1% of 142533 samples. Acceptance: T-RES reads links without TV-READY (FRESH-style mapping before an id is handed out) and settles a chain of at most one link inline, every checker answer unchanged (random-program comparison as for zzysroxw), and those words' share of a cold engine build measured below half of today's. Depends: habu-cut-the-whole-bf6e8afa. Claim: unassigned.
