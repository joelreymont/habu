---
title: "Serve a join on a fact's object text through the text index"
status: open
priority: 2
issue-type: task
created-at: "2026-12-12T04:19:49.041234+01:00"
---

Problem: a SPARQL join on a literal object, `<urn:zen:MINE> rdf:object ?value. ?m rdf:object ?value`, is compiled so Zen's text index (quad_pt, pair_text(p, o_text)) is not used; only a comparison with a constant reaches it (`pair_text(p, o_text) = ANY(...)`, Tender /tmp/kzi/pastq/stage3-new-past.sql). So Tender's past-lot list must write a lot's texts into its query as literals, which makes its length grow with the texts past Zen's 16,159-character query room and needs SPARQL escaping (Tender dot Tender-read-only-the-f1cd4ed7, review of change oqvttznt). Acceptance: such a join probes the text index from the bound side's text, answers unchanged; a Habu test on the SQL shape; Tender's past list can match by the asked fact's IRI. Depends: none. Claim: unassigned.
