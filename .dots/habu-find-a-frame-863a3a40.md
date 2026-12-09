---
title: "Find a frame's variable without walking other frames"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T23:16:17.306779+01:00"
---

Problem: FIND-IN (src/lib/sparql/emit-binding.f:129) walks its key's chain past every other frame's variable of that name when the node's kept variable is another frame's; a nested sub-SELECT chain whose frames reuse ?a ?b ?c takes 4n^2 chain steps (np3: 232 per n^2 instructions). Acceptance: a lookup's cost does not grow with the number of frames naming the key; SQL and peaks unchanged. Depends: none. Claim: unassigned.
