---
title: "Lay hb's require registry as data: no public word marks a program's files"
status: open
priority: 2
issue-type: task
created-at: "2026-11-11T08:09:25.737251+02:00"
---

Problem: tools/hb-build-core.f END-WRITE (:349-357) ends a new hb's build with text that calls REQUIRE-REG:PERSIST (src/core/include.f, public), which fixes PREFIX-N, the count of registry entries the engine provides (REQUIRE-BOOT-LIMIT). Any program can call it and mark its own loaded files as the engine's. The end text runs after SEAL-ENGINE, so it can call only public words, and a --repl program loads after the seal. Commit e24e51b5 on bookmark jerry/regfix ("Delete the boot registry flag words") deletes REQUIRE-REG:BOOT-OPEN, BOOT-FREEZE, REQUIRE-BOOT-N and REQUIRE-BOOT-V; an hb older than f4073f98 writes an end text that calls them, so it lands once the installed hb holds f4073f98. Joel 2026-11-11: 'why do you need REQUIRE-BOOT-FREEZE? are you fixing the symptoms or the cause?'. Not established: whether the link (src/habu/link-data.f) can lay the rows and PREFIX-N into the product's data with no word run in the product. Acceptance: e24e51b5 is on master; the registry's engine rows and PREFIX-N are data the build lays, and no word a program can call sets them. Depends: none. Claim: unassigned.
