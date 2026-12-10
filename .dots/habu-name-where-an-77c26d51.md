---
title: Name where an uncaught throw was thrown
status: active
priority: 2
issue-type: task
created-at: "2026-12-10T21:07:50.116775+01:00"
---

Problem: an uncaught throw's record names only the top-level token running when the throw left the loaded text (src/habu/interpreter.f THROWN-AT and LEFT), because the engine's throw keeps no place; Tender's suites fail at 312 fixture throws saying only RUN. jerry (Habu owner, 2026-12-10): yes to throw recording the thrower's return address, a store only on the throw path. Acceptance: an uncaught throw's record names the word that threw and, where the engine keeps it, its file and line; on arm64 and x86-64. Depends: none. Claim: agent=worker workspace=.jj-ws.noindex/throw-place.
