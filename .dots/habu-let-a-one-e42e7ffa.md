---
title: Let a one-row VALUES start a SPARQL plan
status: active
priority: 2
issue-type: task
created-at: "2026-12-12T01:27:44.836925+01:00"
---

Problem: Tender's GRAPH:EACH-STALE-OF (tender graph.f:2056), run once per tender by the notices tick's re-check, compiles VALUES ?tender {t} into a trailing WHERE ... IN (knowledge.sparql_id($14)) while ?tender's own pattern is a CROSS JOIN LATERAL (... OFFSET 0) keyed on the lot, the LATERAL chain in written order (src/lib/sparql/emit-plan.f :466), so PostgreSQL cannot start from the tender and each call reads every kept or discarded status: 729-747 ms on prod1, 7,890 s of 16,777 s of a day's SPARQL time (47%); 31 -> 112 ms from 4,000 to 12,000 lots in a harness. Evidence /tmp/kzi/slowsq (stale-of-stage2.sql, run2/slowsq-scale.log 1449-1746). Acceptance: a VALUES of one row binding a variable lets the plan start from that variable's patterns, the stale-of statement's plan index-driven from the tender and flat from 4,000 to 12,000 lots, Habu's SPARQL tests pass and a test shows it. Depends: none. Claim: agent=kevin-hvalues workspace=.jj-ws.noindex/kevin-hvalues.
