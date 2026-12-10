---
title: Move the Wasm target fixtures beside their test
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T18:04:11.179537+01:00"
---

Problem: TARGET-CASE moved from test/file-objects.f into test/wasm/hb-build.f, but its fixtures target-*.f still live under test/fixtures/file-objects/. Acceptance: they live where test/wasm's fixtures live and hb-build.f reads them there; wasm-device passes. Depends: none. Claim: unassigned.
