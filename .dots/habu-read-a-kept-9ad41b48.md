---
title: "Read a kept row's lookup in an OPTIONAL once"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T09:49:39.206212+01:00"
---

Problem: an OPTIONAL reading a slot with a lookup of a row the level already joined by a unique subject joins that row again, as with SELECT * WHERE { ?y <urn:a> ?c . ?y <urn:t> ?k OPTIONAL { ?y <urn:na> ?a } } on a store where urn:t and urn:na read one table by a unique id and urn:na's object has a lookup (/tmp/carl-runs5p/store.json, s2.rq): LEFT JOIN k.n AS t1 LEFT JOIN t.al AS t1o ... beside CROSS JOIN k.n AS t3; without the lookup the OPTIONAL reads the kept row (TEST-RUN-ROW). Acceptance: such an OPTIONAL joins the row once and only its lookup, LEFT; answers equal; a test that fails on master. Depends: none.
