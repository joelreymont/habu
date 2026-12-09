---
title: Reject an out-of-range count as its format
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T23:10:39.761385+01:00"
---

Problem: src/lib/sparql/store.f:1035-1041 READ-BYTES reads a description's `bytes` with JSON:READ-INT, which for an integer above 9223372036854775807 throws E-JSON-READ-NUMBER with a fix naming READ-U64 or READ-FLOAT, while src/lib/sparql.f:27-28 says a description or keys text not in its format throws JSON:E-MEMBER. The keys text's fan counts (change rrrmkzow, not landed) share the cause. Acceptance: such a count is rejected with E-MEMBER, at its place, with its format's own expected text and fix; a test each. Depends: none. Claim: unassigned.
