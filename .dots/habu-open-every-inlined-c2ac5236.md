---
title: Open every inlined call through one writer
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T13:14:35.290044+01:00"
---

Problem: a statement's store and inlined SQL function calls (shape in/out, digests, sparql.* LANGUAGE sql runtime functions) are opened at about 25 sites in src/lib/sparql/emit-*.f, each writing the name and ( itself, so nothing can count the calls a rel's text holds; the planner bound (FILTER charge, pmr-fold3) needs that count per rel. Acceptance: one word opens every such call; every site listed in /home/joel/carl-briefs/zen-load/pmr-fold3-handoff.md's agent report calls it; statements byte-identical. Depends: none.
