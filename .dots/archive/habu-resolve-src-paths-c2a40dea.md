---
title: Resolve source paths below a canonical root
status: closed
priority: 2
issue-type: task
created-at: "2026-12-24T06:55:40.582239+01:00"
closed-at: "2026-12-24T07:21:23.580220+01:00"
---

Problem: a warm build makes ~8,000 readlinkat calls through glibc realpath (CANON-N src/core/include.f:430): ROOT-ENTER (:1000) resolves the workspace root again on every file load (1,711 calls), and every resolution walks from / though its root is already canonical; owner-root misses under W/tools pay 23 calls each, uncached (measurement /tmp/jerry-bugs/measure-link.md, B4; ~5.5 ms per warm build). Acceptance: a root ROOT-ENTER already holds canonical is not resolved again; a path under a canonical root resolves only the components below it; what every request resolves to is unchanged; readlinkat count per warm build before and after. Depends: none. Claim: unassigned.
