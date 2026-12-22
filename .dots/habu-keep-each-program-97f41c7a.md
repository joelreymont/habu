---
title: "Keep each program's object of a shared file"
status: open
priority: 2
issue-type: task
created-at: "2026-12-22T18:11:49.416092+01:00"
---

Problem (norbert, /tmp/norbert-writes.md; cause by RCA /tmp/jerry-objkey-out/evidence.md, 2026-12-22): src/habu/linker.f OBJECT$ (~784) names an object by target, layout basis, mode and source path, but whether it links depends on what the building program loaded before the part (docs/architecture.md "Builds": a link repeats its load exactly), so Zen's server.f, server-seed.f and migrations.f (all mode app) fail each other's objects and rewrite them on every run (134 MB for server after seed). About 60% of those failures are spelled-name matches wider than lookup (dot habu-match-a-spelled-30603f6b); the rest come from load order. Acceptance: building those programs in turn after one build of each rewrites no object whose sources are unchanged; the cache's growth stated and bounded. Depends: habu-match-a-spelled-30603f6b (re-measure after it). Claim: unassigned.
