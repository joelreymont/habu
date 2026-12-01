---
title: A rejected require gives its requirer no false rejections
status: open
priority: 2
issue-type: task
created-at: "2026-12-01T21:39:55.506416+01:00"
---

Problem: when a required file is rejected, the checker misjudges its requirer's calls of that file's words: in /tmp/carl-u42/esc (Habu 038796fe with src/lib/sparql.f's requires of emit-candidate.f and emit-triple.f deleted), `bin/hb --load tools/check.f -- --verify-only src/lib/sparql/emit-test.f` prints the 3 true E-UNREQUIRED of sparql.f and 6 false E-LOCAL-ESCAPE at emit-test.f's calls of SPARQL:PARSE (:1869, :1908, :1978, :1998, :2024 and one more), which vanish once sparql.f loads. Acceptance: that run reports sparql.f's rejections and none in emit-test.f, and a word whose file was rejected never yields a rejection at its caller that the file's acceptance removes. Depends: none.
