---
title: "Call STR:ASCII? from the SPARQL emitter and zip"
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T00:04:36.563743+01:00"
---

Problem: src/lib/sparql/emit-filter.f:933 and src/lib/zip-raw.f:699 each define a private ASCII? ( str -- bool ), the test src/lib/string.f's STR:ASCII? now answers. Acceptance: both private words are deleted and their callers (emit-filter.f REGEX-TEST?, emit-expression.f FRAGMENTED, zip-raw.f NAME-FLAGS) call STR:ASCII?; emit-test.f and the zip tests pass. Depends: the Habu install that carries STR:ASCII? (an agent's installed engine must have it before lib code calls it). Claim: unassigned.
