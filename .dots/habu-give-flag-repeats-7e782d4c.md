---
title: "Give FLAG-REPEATS's temporary arena a true reason or drop it"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T15:24:48.140593+01:00"
---

Problem: src/lib/sparql/parse.f ~423-424 says a CUT keeps a chunk the seen vectors grew into, the kept chunk 070f6493 removed; that comment is FLAG-REPEATS's only stated reason for its temporary child arena (~429-431), a NEW-IN per parse with filter groups. Acceptance: the child goes if compile peaks and statements stay equal once a cut arena's spare chunk is never counted (dot habu-keep-an-arena-d79972c8), else its comment states the reason it is needed. Depends: habu-keep-an-arena-d79972c8. Claim: unassigned.
