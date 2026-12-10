---
title: "Check a word's effect without a text round trip"
status: active
priority: 2
issue-type: task
created-at: "2026-12-10T23:10:23.784809+01:00"
---

Problem: src/core/render.f CHECK-FACTS and FACTS-SAME-AT? render each word's effect to text, parse it back and rebuild it, 52M of the 207M cycles CHECK:DEFINITION spent on 172 constructor words; declaring a plain colon word costs about 170K instructions. Acceptance: why the effect goes through text is named at its words; the check compares effects without the round trip, with the same verdicts on the checker's suites, or the hunt shows why it cannot; a 172-word stub's load measured before and after. Depends: none. Claim: agent=worker workspace=.jj-ws.noindex/facts-trip.
