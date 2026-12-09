---
title: "Keep a renewed link's tokens across a failed save"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T13:25:33.079673+01:00"
---

Problem: src/lib/net/oauth-link.f TOKEN: when a renewed link's file cannot be saved, TOKEN throws and the file keeps the old tokens until a later renewal saves it; with a server that rotates refresh tokens, a restart before then loses the link (Fable review of the OAuth link stack, finding L1). Acceptance: a renewed link whose save failed is saved again by the next TOKEN for its key, renewal or not, and a test shows a restart after that retry keeps the link; the WebSession spec models the unsaved state. Depends: habu-let-an-app-d4ee3bed. Claim: unassigned.
