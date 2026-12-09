---
title: Look up each VALUES member once a compile
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T11:51:06.691691+01:00"
---

Problem: zq-tender line 953 (store and keys of a Zen load) makes 336 FIND-MEMBER calls for 306 distinct (set, name) pairs; the extra come from callers other than the VALUES passes, e.g. MEMBER-PLACE's uncached path (src/lib/sparql/emit-candidate.f). Acceptance: FIND-MEMBER calls equal the distinct pairs on that query; same SQL; no peak up. Depends: none.
