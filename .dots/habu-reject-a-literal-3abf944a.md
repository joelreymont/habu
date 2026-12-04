---
title: Reject a literal predicate in a store
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T13:06:34.385081+01:00"
---

Problem: src/lib/sparql/store.f reads a source's p slot {"term": t} as any constant term, so a store description whose source has a literal predicate is accepted, though an RDF predicate is an IRI; such a description is the host's defect. Acceptance: a source whose p is a literal term is rejected at its place with what was expected and the fix; a test holds it. Depends: none. Claim: unassigned.
