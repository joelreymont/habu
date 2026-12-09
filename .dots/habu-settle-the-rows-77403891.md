---
title: Settle the rows-call fallback past CALLS-MOST
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T16:45:52.624634+01:00"
---

Problem: a statement's parameters stay live in the query's 1 MiB arena at 24 bytes or more each, so a statement holds at most 43,690 (rnukrmnz's comment on NEW-PARAMETER, src/lib/sparql/emit-parameter.f), under CALLS-MOST's 49,135; the fallback that writes rows calls another way past CALLS-MOST (+ROWS-F, src/lib/sparql/emit-binding.f ~:212) then never runs, unless a rows call made inside a trial counts toward it. Acceptance: either a test that reaches the fallback, or the fallback and CALLS-MOST deleted with the bound stated where parameters are made; statements identical. Depends: none.
