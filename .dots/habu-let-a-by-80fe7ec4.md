---
title: Hold swai SEQ's keys by value
status: open
priority: 2
issue-type: task
created-at: "2026-12-03T19:43:13.389906+01:00"
---

Problem: swai's SEQ allocates one key per element (SolidWorksAI swai/src/seq/seq.f :24-30) because Habu rejected a generic structure holding a type parameter by value as a vector element; Habu accepts it now, but swai runs the installed Habu. Acceptance: swai's SEQ holds its keys by value, its tests passing on the installed Habu. Depends: an install of Habu master that holds "Name the field a stored linear type holds". Claim: unassigned.
