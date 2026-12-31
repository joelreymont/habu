---
title: "Build the wasm tests into the run's root"
status: open
priority: 2
issue-type: task
created-at: "2026-12-31T14:48:16.230186+01:00"
---

Problem: test/wasm/hb-build.f, differential.f and storage-test.f run tools/hb-build.f with neither the run's out root nor one of their own, so a full suite writes 365 objects into the checkout's .out and compiles Habu's files cold once for them; one wasm build in test/file-objects.f stays cold too. Acceptance: a full suite writes nothing under the checkout's .out, and a wasm build in a test compiles no file an earlier build of the run compiled. Depends: none. Claim: unassigned.
