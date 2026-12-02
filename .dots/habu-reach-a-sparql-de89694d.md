---
title: "Reach a SPARQL node's part without a second lookup"
status: open
priority: 2
issue-type: task
created-at: "2026-12-02T13:09:43.576474+01:00"
---

Problem: src/lib/sparql/syntax.f PART@ resolves the node, then PLACE-OF resolves it again through LAYOUT and NODE-K; segs.f SEG-AT divides by 32. These words are 22-30% exclusive of every profiled compile. Acceptance: PART@ takes the layout from the node it holds and SEG-AT shifts and masks; compile and parse measured lower, SQL byte-identical. Depends: none.
