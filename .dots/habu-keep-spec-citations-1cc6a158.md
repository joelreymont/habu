---
title: Keep spec citations of code lines from going stale
status: open
priority: 2
issue-type: task
created-at: "2026-12-21T13:22:17.957639+01:00"
---

Problem: spec/*.tla and spec/README.md cite code as file:line (e.g. task.f:2049), and every change above a cited line makes it wrong silently: on 2026-12-21 the TaskPark landing needed norbert's F7 pass and lanes jb-parkland and jb-agentcite to move about 20 citations (Agent.tla had ten stale since earlier changes), and nothing reports a stale one. Acceptance: a check, run by the suite, that every citation in spec/ of a Habu source line names a line holding the word or text it cites (citations carry the word, e.g. HALT-UNWIND task.f:1482), failing on a stale one with the line it should name; the existing citations pass it. Depends: none. Claim: unassigned.
