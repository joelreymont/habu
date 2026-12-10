---
title: "Bind a group's column in its narrowest shape"
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T17:40:21.080646+01:00"
---

Problem: MERGE (src/lib/sparql/emit-binding.f, about :1937-1944) keeps the first always binding of a variable when two rank alike (RANK :937-940 gives every native shape 2), so when a group binds ?m by a table of a part shape within id and by one of shape id, the group's column shape depends on which joins first. A kept EXISTS's lookup finding (un9b) leaves the shape test out for this reason, so in that case a table is ordered as if looked up and read whole. Acceptance: of two related always-binding shapes (KINDS-COMPATIBLE?, WITHIN?) the column takes the narrower in any join order; a test on test/sparql/wide-store.json's part shapes shows the same column shape in both orders and the lookup written. Depends: none. Claim: unassigned.
