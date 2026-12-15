---
title: Say what TEST-DEFERRED covers at a load
status: active
priority: 2
issue-type: task
created-at: "2026-12-15T22:35:02.275755+01:00"
---

Problem: test/load-reject-diag-test.f TEST-DEFERRED's comment and label say that under a rendering statement's mark CHECK leaves an undefined name to the run (VERDICT-DEFERRED), but no load-time code writes an unseen mark (probes of 12-15: an undefined name after an evaluate is E-UNDEFINED from the checker), so the test may cover a plain undefined name while its text claims the deferred path. Acceptance: the test's comment and label state the path it covers, shown by a probe; where the deferred path has another test or none, that is stated in the report. Depends: none. Claim: agent=stuart workspace=.jj-ws.noindex/deferred-text.
