---
title: "Book a fully arrived model answer's usage at a halted take"
status: open
priority: 2
issue-type: task
created-at: "2026-12-21T21:26:12.505393+01:00"
---

Problem: a model answer that has fully arrived is given up at a halted take, with its usage: curl.f NEXT-TAKE checks HALT-LEFT? before a ready answer; model.f HALT-CUT lands E-CANCELLED; no journal put, outcome cancelled, tokens null (carl, reproducer /tmp/carl-paid/halt-ready.f; documented at model.f:112-115). The tokens were paid for. Acceptance: a halted take whose answer fully arrived books its usage and journals it (outcome and tokens as a completed call), then serves the halt; the documented contract says so; a test. Depends: none. Claim: jerry.
