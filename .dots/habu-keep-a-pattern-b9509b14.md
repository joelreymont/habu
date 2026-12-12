---
title: Keep a pattern shared by constant-driven union arms driven by them
status: open
priority: 2
issue-type: task
created-at: "2026-12-12T03:28:48.680101+01:00"
---

Problem: Tender's past-lot list (tenderd/similar.f LIST-QUERY, change oqvttznt) unions arms each driven by a constant (a label's literal, a scope fact's lexemes, live tags) that share one reified pattern (?m id:assertion true; rdf:subject ?lot; rdf:predicate ?pred, with a produced-by NOT EXISTS); Habu hoists the shared pattern into a CTE over every lot fact (quad_s_kind, 125,903 rows at 4,000 lots, 181,899 at 12,000 plus 8,000 unrelated), so the read grows with lots that share nothing: 440 ms then 1,354 ms on /tmp/kzi/pastq (stage2/stage3-new-past.txt, stage3-new-past.sql). Acceptance: the shared pattern is probed from each arm's constant-driven rows (index on the pattern's subject), answers unchanged; a Habu test on the SQL shape; the harness's list statement flat from stage 2 to 3. Depends: habu-filter-a-union-1659c67b (same union emission). Claim: unassigned.
