---
title: Find where a 400-source SPARQL compile spends its time
status: closed
priority: 2
issue-type: task
created-at: "2026-11-30T16:22:23.300414+01:00"
closed-at: "2026-11-30T16:34:48.547121+01:00"
---

Problem: over 400 sources each with its own rows F and subject shape, a 5-pattern query on one subject compiles in about 2.0 s against 0.9 s for one source and one pattern. ORIGIN-BRANCH sums the chain's occurrences again per branch, SAME-ROW? recomputes ROWS-UNION? and ROWS-APART? per pair, +JOINED scans every choice per branch and folded union; which of these, or what else, holds the time is unmeasured. Acceptance: the compile's time attributed by word; work repeated per branch or pair done once where it shows. Depends: none. Claim: unassigned.
