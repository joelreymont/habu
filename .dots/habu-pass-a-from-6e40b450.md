---
title: "Pass a from call's and a lookup's literals once"
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T02:25:56.208779+01:00"
---

Problem: plain from calls (Zen's knowledge.sparql_evidence_history and _latest) and a key's lookup ANY('{..}'::integer[]) text repeat their literals in every read, as rows calls did before ysprlwqr. Acceptance: measured on Zen's corpus, the bytes these repeats take; where above 1% of the corpus, each literal goes once as a shared parameter with plans unchanged, else the dot closes with the measurement. Depends: 549bd0f8.
