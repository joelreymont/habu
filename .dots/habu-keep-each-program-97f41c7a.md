---
title: "Keep each program's object of a shared file"
status: active
priority: 2
issue-type: task
created-at: "2026-12-22T18:11:49.416092+01:00"
---

Problem (norbert, /tmp/norbert-writes.md, 2026-12-22): src/habu/linker.f OBJECT$ (~784) names an object by target, layout basis, mode and source path; HEADER-CK's key (~3478) is not in the name, so Zen's server.f, server-seed.f and migrations.f (all mode app) fail each other's objects and recompile and overwrite them on every run, about 28 MB/s and most of the build syncs on spark. Acceptance: building those programs in turn after one build of each rewrites no object whose sources are unchanged; the cache's growth stated. Depends: none. Claim: agent=jerry workspace=.jj-ws.noindex/jb-objkey (cause first).
