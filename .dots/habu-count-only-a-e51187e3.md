---
title: "Count only a throwing edge as a word's throw"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T13:55:28.143997+01:00"
---

Problem: XEDGES-OTHER? (src/core/checker.f ~9092, called from WALK-FACTS src/core/check-walk.f:1666) counts every XEDGE-FIXED edge as a throw, so a word whose only fixed edges are ARG-LOSE's or a literal's below-edge (CF-SEMIQ) gets CTL-THROW though no path of it throws, and its callers lose cells under catch. Acceptance: a word with fixed edges and no throwing path has no CTL-THROW; a case in test/catch-stale-suite.f shows a caller's cell kept. Depends: none. Claim: unassigned.
