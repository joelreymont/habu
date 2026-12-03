---
title: Say what HAVING may name in place of a SELECT alias
status: open
priority: 2
issue-type: task
created-at: "2026-12-03T23:52:51.643632+01:00"
---

Problem: src/lib/sparql/validate.f GROUPED-LEAF/GROUP-FIX reject HAVING (?n > 1), where ?n is SELECT's (COUNT(?x) AS ?n), with 'add ?n to GROUP BY or wrap it in SAMPLE(?n)', a fix that is wrong: HAVING runs before SELECT names ?n (SPARQL 1.1 18.2.4). Seen in Zen's simulated load (corpus line 488, base sap). Acceptance: the rejection's fix tells the writer to write the aliased expression, e.g. HAVING (COUNT(?scenario) > 1); a syntax-test case shows it. Depends: none.
