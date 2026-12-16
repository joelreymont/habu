---
title: "Keep the open package's name between lookups"
status: open
priority: 2
issue-type: task
created-at: "2026-12-16T19:18:05.188189+01:00"
---

Problem: CHECKER-RESOLVE:AUTHORITY (src/core/checker.f) recomputes the open package's name through PKG-LIVE-XT (xref.f LIVE) on all 555,442 calls of the Zen load (about 1.2% inclusive; master d668a98a), while its inputs changed only 828 times. Acceptance: a lookup reads the answer kept since its inputs last changed; exact (the 9351 programs identical); the Zen load's instructions lower and cycles no higher; warm = cold. Depends: none.
