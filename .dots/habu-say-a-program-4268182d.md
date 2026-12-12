---
title: Say a program read from a stream is not a file
status: open
priority: 2
issue-type: task
created-at: "2026-12-12T07:53:41.122458+01:00"
---

Problem: 'cat x | hb /dev/stdin' on Linux answers E-MISSING-SOURCE, status 70: realpath of /proc/self/fd/0 resolves to pipe:[N] and fails (src/core/include.f CANONICAL :721, then MISSING-SOURCE :1867 at xuoxtowk b65bb888), so the record says a file is missing when stdin is a stream; macOS would say it is not a regular file (rv-progread-report.md, maki tim/.out/lane, 2026-12-12; on master too). Acceptance: a program path that names a stream is rejected as not a regular file on Linux and macOS alike, held by a case. Depends: none. Claim: unassigned.
