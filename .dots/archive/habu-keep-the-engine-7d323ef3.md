---
title: "Keep the engine's stamp across a hard link"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-22T18:40:33.785013+01:00"
closed-at: "2026-12-22T18:47:09.559654+01:00"
---

Problem (tim, 2026-12-22): src/lib/engine-id.f KEY$ is the engine file's ctime and size; a hard link (perf's build-id cache, an engine linked into a workspace's bin/), chmod or rename moves ctime, so tools/memory-report.f rejects the profile as another engine's and src/lib/build-out.f takes the engine for another and removes its output tree. Acceptance: the stamp is unchanged by a hard link, chmod or rename and changes when another file replaces the engine's. Depends: none. Claim: agent=jerry workspace=.jj-ws.noindex/jb-enginekey
