---
title: Compile a union branch in a bounded share of the arena
status: open
priority: 2
issue-type: task
created-at: "2026-12-15T23:35:14.453417+01:00"
---

Problem: each union branch { ?y <urn:b> ?oK } (about 27 characters) inside an EXISTS adds about 2.5 KB to the compile arena's peak apart from its SQL, so 407 such branches (an 11 KB query) are rejected on the 1 MiB arena and a 16,384-character query of them (607) never compiles (probe /tmp/carl-fx5c/q/p3-NNN.rq). Acceptance: a 16,384-character query of such branches compiles within 1 MiB. Depends: none. Claim: unassigned.
