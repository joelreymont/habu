---
title: One scan word for the first byte a predicate rejects
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T12:04:42.595774+01:00"
---

Problem: src/lib/net/http-request.f NON-TOKEN-AT, NON-VALUE-AT and NON-URI-AT are one loop with three byte predicates. Acceptance: one word taking the predicate replaces the three; the http suite passes unchanged. Depends: none. Claim: unassigned.
