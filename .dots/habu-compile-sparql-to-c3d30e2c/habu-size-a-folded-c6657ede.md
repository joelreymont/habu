---
title: "Size a folded SPARQL branch's bindings once"
status: closed
priority: 2
issue-type: task
created-at: "2026-11-30T15:49:13.404676+01:00"
closed-at: "2026-11-30T16:21:20.583664+01:00"
---

Problem: src/lib/sparql/emit.f JOINS sizes a branch's bindings for its own pattern; +ROW-SLOTS then appends each folded pattern's, and each growth leaves the old vector dead in the run region (288,000 of 576,000 B at k=5 over 400 sources). Acceptance: a branch's bindings vector is made once at the size its own and folded patterns need; statements byte-identical. Depends: none. Claim: unassigned.
