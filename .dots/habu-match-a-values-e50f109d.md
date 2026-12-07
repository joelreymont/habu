---
title: Match a VALUES list against a spread by key
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T21:24:45.388541+01:00"
---

Problem: a one-variable VALUES lowers to ?v IN (terms) only where a triple reads the variable from one slot (src/lib/sparql/emit-item.f ONE-SLOT-READS?, +VALUES); against a several-column slot (a cols spread) it is compared term by term (emit-binding.f SAME-SQL), so Zen's VALUES over rdf:object reads every statement of the base: 95,206 buffers on master, 207,335 on Zen lane 4137c6fc, growing with the base (Zen AGENTS.md: cost grows with what a request reads, never with its base). Design: /home/joel/carl-briefs/zen-load/mkey-design-out.md Part 2. Acceptance: a one-variable VALUES of untyped constants against a cols slot matches each entry that takes a member by its key or column IN list, entries taking none omitted; Zen's query 9 of /tmp/carl-zo/fix.py reads at most master's buffers; answers unchanged; statements without such a VALUES unchanged. Depends: 14250d8c.
