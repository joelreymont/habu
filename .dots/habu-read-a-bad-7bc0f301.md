---
title: Read a bad key told in a stream
status: open
priority: 2
issue-type: task
created-at: "2026-12-23T09:33:55.384739+01:00"
---

Problem: a key the provider refuses inside a response of status 200 (error code invalid_api_key) is E-HTTP (src/lib/net/model.f ERROR-FAULT), so the call ends at once and is not rested as a refused key is. Seen in the code, not on a provider. Acceptance: such an error is E-KEY with its key fault rejected, resting under RESEND-WAIT!; a test with the stand-in's stream shows it. Depends: none. Claim: unassigned.
