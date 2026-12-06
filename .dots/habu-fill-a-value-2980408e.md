---
title: "Fill a value's binding where the caller wants it"
status: open
priority: 2
issue-type: task
created-at: "2026-12-06T23:47:05.092809+01:00"
---

Problem: VALUE-AT (src/lib/sparql/emit-plan.f) answers a binding record it allocates in plan AL for every caller, so VALUE-OVER's (emit-alias.f), COMPUTE-VALUE's and CONSTANT-VALUE's answers stay dead in the statement arena once copied: about 104 bytes an alias, 50,024 at emit-test's counts k=480. Acceptance: VALUE-AT fills a binding its caller gives, VALUE-OVER gives its own, and the counts family's peak at k=480 drops by the bytes these held, SQL unchanged. Depends: none. Claim: unassigned.
