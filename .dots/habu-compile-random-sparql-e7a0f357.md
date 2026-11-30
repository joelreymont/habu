---
title: Compile random SPARQL combinations alike
status: open
priority: 2
issue-type: task
created-at: "2026-11-30T12:03:41.708553+01:00"
---

Problem: the memory changes to the SPARQL compiler must keep statements and parameters byte-identical, and two of them broke only for one combination of constructs that no test held. Acceptance: at least 3,000 random queries per store, combining every construct the compiler takes, compile to the same statement, parameters and rejection on the stack as on its base, with no fault and no peak above 1 MiB. Depends: none.
