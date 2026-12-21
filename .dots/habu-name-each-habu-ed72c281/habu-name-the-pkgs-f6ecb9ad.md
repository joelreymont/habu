---
title: Name the packages of src/lib/net after their files
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T22:23:39.908031+01:00"
---

Problem: 11 files in src/lib/net define a package not named after the file, or none: src/lib/net/event-stream-test.f src/lib/net/event-stream.f src/lib/net/http-arena.f src/lib/net/http-basic.f src/lib/net/http-request.f src/lib/net/http-response.f src/lib/net/http-router.f src/lib/net/http-static.f src/lib/net/mcp-routes.f src/lib/net/test-bearer.f src/lib/net/ws-frame.f. Acceptance: as the parent's (habu-name-each-habu-ed72c281): each file follows the module rule (docs/forth.md "Packages"): a subject's files are parts of its package, named for sub-subjects, never operations, consumer-called words kept or moved in the one notified install, root words kept visible, the suite passing before and after, entries leaving the package test's list. Depends: habu-fail-the-suite-3ef51319. Claim: unassigned.
