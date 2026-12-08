---
title: Delete the second source reader
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T00:27:54.942397+01:00"
blocks:
  - habu-give-the-editor-69347051
---

Goal: src/habu/verify-source.f, the checker's verifier overlays, the deferred-body facts and W-CHECK-DEFERRED are deleted, and the docs drop the limits they caused. Acceptance: rg 'VERIFY:|verify-source|source-discovery' over src, tools, test and docs finds nothing; the engine converges and the suite passes. Depends: the editor on hb --check. Claim: unassigned.
