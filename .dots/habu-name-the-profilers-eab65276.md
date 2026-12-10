---
title: Name the profilers in forth.md
status: active
priority: 2
issue-type: task
created-at: "2026-12-10T20:24:07.587920+01:00"
---

Problem: docs/forth.md, which agents read at the heading forth-card.md names, mentions no profiler; the sampling profiler (src/habu/profiler.f) is described only in docs/debugging.md 'Sampling profiler', so an agent asked why a program is slow or large never meets it (Joel, 2026-12-10: 'it should be mentioned in forth.md, make sure it is'). Acceptance: forth.md has a heading on profiling that names each profiler Habu has, what it measures and where its use is described; forth-card.md names that heading. Depends: none. Claim: agent=worker workspace=.jj-ws.noindex/prof-doc.
