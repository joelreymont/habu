---
title: "Store a model call's outcome code and text together"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-22T18:18:32.920593+01:00"
closed-at: "2026-12-22T18:34:11.834298+01:00"
---

Problem (gate-release lane, 2026-12-22): src/lib/net/model.f OUTCOME! (~817) stores the code before CAUGHT-TEXT! allocates its text, so a failed allocation leaves the call with the new code and the previous outcome's text, and OUTCOME-THROW throws that mismatched pair. Acceptance: a failed text store leaves the call's previous code and text, or both new; a test shows it. Depends: none. Claim: agent=jerry workspace=.jj-ws.noindex/jb-outcome.
