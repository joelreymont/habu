---
title: "Sort a document's solutions once"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T21:02:54.158848+01:00"
---

Problem: an unsliced SELECT's JSON document (src/lib/sparql/emit.f, the document word near :303-311) sorts its solutions three times: by the ORDER BY keys into q.i, by q.i again for the window's running byte total (sum(...) OVER (ORDER BY q.i ...)), and by r.n in string_agg(r.b ORDER BY r.n). At 100,000 rows each is an external merge of about 17 MB (sl review of dot cc63bdc0). Acceptance: one sort of the solutions per document, answers and the byte limit unchanged; EXPLAIN ANALYZE on a 100,000-row store shows one Sort node, and backend CPU is not higher at 100 or 100,000 rows. Depends: none. Claim: unassigned.
