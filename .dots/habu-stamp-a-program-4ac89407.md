---
title: "Stamp a program build's hb revision for its REPL banner"
status: open
priority: 2
issue-type: task
created-at: "2026-12-21T18:01:31.445177+01:00"
---

Problem: a program built with --repl prints "Checked Forth 1.3.0 (unknown)": a program build stamps no hb revision (tools/hb-build-core.f:760-763) (carl). Acceptance: the banner names the building hb's revision; a test shows it. Depends: none. Claim: unassigned.
