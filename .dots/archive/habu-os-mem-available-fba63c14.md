---
title: "OS-MEMORY:AVAILABLE answers on macOS"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-23T20:18:57.167544+01:00"
closed-at: "2026-12-23T20:26:39.390085+01:00"
---

Problem: OS-MEMORY:AVAILABLE throws E-AVAILABLE on macOS (src/lib/os-memory.f header); LIMIT now answers there (fba7cb85), AVAILABLE does not, so any macOS caller of it fails (found by the LIMIT lane). Acceptance: on macOS AVAILABLE answers the memory a process can still take, from the Mach VM statistics the OS gives (free plus reclaimable pages times the page size), cited to Apple's headers; Linux and Windows unchanged; macOS proved by cross-build until a Mac is reachable. Depends: none. Claim: unassigned.
