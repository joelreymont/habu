---
title: Read SPARQL slot members in any order
status: closed
priority: 2
issue-type: task
created-at: "2026-11-30T20:25:31.710020+01:00"
closed-at: "2026-11-30T20:41:36.241997+01:00"
---

Problem: src/lib/sparql/store.f SKIPS and UNREAD? leave a member's value unread once term or cols was seen, and ONE-END and BESIDE-CHECK never reject it: {"term": t, "key": k} is accepted where {"key": k, "term": t} is rejected; the same for shape, unique and notnull beside term and shape beside cols. Acceptance: either order of each pair gives one rejection at the member's place, which store-test asserts. Depends: none. Claim: unassigned.
