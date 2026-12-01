---
title: "Delete JSON's ASCII write mode"
status: open
priority: 2
issue-type: task
created-at: "2026-12-01T10:13:39.570464+01:00"
---

Problem: JSON:WRITE-ASCII! (src/lib/json/write.f, writer field ascii :30, JW-ASCII@ :103) is called only by json-write-test.f:611, :624; no Habu code or consumer sets it. Uncalled public words are deleted. Acceptance: WRITE-ASCII!, the ascii field, its branches, its tests and the json.f:44 doc line are gone; the suite passes. Depends: none.
