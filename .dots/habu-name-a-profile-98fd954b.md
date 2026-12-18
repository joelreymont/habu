---
title: Name a profile span by its owner, not by a cell holding its start
status: open
priority: 2
issue-type: task
created-at: "2026-12-18T10:39:58.734078+01:00"
---

Problem: src/habu/memory-profiler.f names a span after any DKIND:ADDR cell that holds the span's start, so MEM:ALIGNED-END (src/lib/memory.f:110), which holds an allocation's end, names whatever span starts there: 336 kB in /tmp/carl-hbmem/mp-entry.txt and 1024 kB in mp-cli.txt (spark), absent on a rerun; that span's real owner goes unreported. Acceptance: a span is named only by what made or owns it; the memory suite has a case where a cell holds a span's start without owning it and the span keeps its owner's name. Depends: none. Claim: unassigned.
