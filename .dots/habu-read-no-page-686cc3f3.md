---
title: Read no page at a warm open
status: open
priority: 2
issue-type: task
created-at: "2026-12-20T19:49:05.035739+01:00"
---

Problem: every local open reads and checks its root page once: generated ADMIT-ROOT (src/lib/db.f, LEAN GENERATED ADMIT-ROOT; lean-habu RootOpen.lean) reads the root page with READ-PAGE before it sets COMMITTED-END, and KIND-AT marks and answers only pages up to COMMITTED-END, so a fresh handle (Zen opens one per call, zen-mcp.f WITH-SNAPSHOT and WITH-NATIVE-WRITER through DB:WITH-SESSION) finds the root page unmarked and leaves it so, whatever the process checked before. ADMIT-SERVED (src/lib/db.f) is the model: it sets COMMITTED-END to the record's root before ADMIT-ROOT. Acceptance: ADMIT-ROOT sets COMMITTED-END to the record's root before its root-page read, with lean-habu's proofs and pins moved; a repeated Zen query's snapshot open reads 0 pages. Depends: none. Claim: unassigned.
