---
title: Extract the TLA+-specified machines
status: open
priority: 2
issue-type: task
created-at: "2026-12-22T15:23:00.199745+01:00"
---

Problem: spec/ holds 66 TLA+ specs that TLC checks, but the code they model (pools, tasks, a connection's life, a call's sends; ~2.5k lines for pools and tasks) is hand-written, so model and code can drift. Acceptance: each such machine's code is extracted from a Lean model tied to its spec, as the extractor design settles. Depends: the verified extractor. Claim: unassigned.
