---
title: "Read an EXISTS's rows by its outer row's key"
status: open
priority: 2
issue-type: task
created-at: "2026-12-13T19:19:31.276340+01:00"
---

Problem: an EXISTS whose rows read meets an outer subject binding a key binds (Zen's ?b rdf:subject id:K . FILTER EXISTS { ?b id:choice ?c }) becomes a semi join that reads quad_choices by base with no index condition, once per outer row, under statistics that undercount o_choices (Zen dot zen-read-sparql-sources-4b9e4595; plans in /tmp/psrc-design). Written with the outer key inside an OFFSET 0 fence around the rows source and its tests outside (design D3, /tmp/phil-psrc/design.md), PostgreSQL runs a correlated SubPlan on quad_pkey. Acceptance: such an EXISTS reads by the key in every statistics state Zen's docs/development.md 'Reads by key' names, answers unchanged, and every statement of the corpora and the deep union, MINUS and EXISTS nests to depth 32 still ends within 1 s past a statement_timeout of 8 s on uf10. Depends: none. Claim: unassigned.
