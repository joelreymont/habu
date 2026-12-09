---
title: "Read a predicate's ends as rows and subjects"
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T00:34:28.969884+01:00"
---

Problem: Zen's paged recount (Zen dot zen-estimate-a-link-2f8b8963) counts a predicate's rows and distinct subjects only; Habu's keys text documents and reads three counts, [r, s, o] (src/lib/sparql/store.f READ-FAN, FAN-OBJECTS), and nothing reads the objects. Acceptance: the ends form is {"keys": a, "ends": [r, s]}; three counts are rejected; FAN-OBJECTS is gone; store-test covers both. Depends: none.
