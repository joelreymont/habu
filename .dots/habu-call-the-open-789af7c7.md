---
title: "Call the open package's provider without a defer"
status: open
priority: 2
issue-type: task
created-at: "2026-12-16T19:35:34.626301+01:00"
---

Problem: PKG-LIVE-XT (src/core/checker.f :2616, :2810-2812) is a defer xref.f (src/habu/xref.f :226-231) re-points, justified only by load order: checker.f loads before xref.f (src/habu/boot-files.f :94, :122), and the files between take the package name from the folded mirror. Acceptance: the checker calls one provider by a plain call, with the files checked before xref.f named as today; the 9351 programs identical. Depends: habu-keep-the-open-feee8b49.
