---
title: Treat a damaged build object as a miss
status: active
priority: 2
issue-type: task
created-at: "2026-12-22T18:11:49.427216+01:00"
---

Problem (norbert, 2026-12-22): src/habu/linker.f READ-SEALED (~3822) stops the build on an object that is not SOUND?, so a warm build fails where a cold one would not (AGENTS.md), and FS:PUBLISH-CACHED (src/lib/fs-mutate.f ~2145) fsyncs every staged object only so a crash cannot leave one torn, about 140 syncs/s on spark. Acceptance: any damaged object, the kernel object's included, is recompiled from source and replaced (Joel 2026-12-22: "any damaged (not torn!) object file should be recompiled from source"), through the one object path of dot habu-build-every-obj-99f8aba5; PUBLISH-CACHED syncs nothing once every reader of its files treats a damaged file as a miss; a test damages an object and the next build passes. Depends: habu-build-every-obj-99f8aba5 (its design). Claim: agent=jerry workspace=.jj-ws.noindex/jb-objmiss.
