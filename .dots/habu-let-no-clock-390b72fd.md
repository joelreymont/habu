---
title: "Let no clock decide check-signal's deadline case"
status: open
priority: 2
issue-type: task
created-at: "2026-12-30T05:58:10.459201+01:00"
---

Problem: test/check-signal-test.f LATE-BODY (:453-467) asserts the subject reported within DEADLINE-MS (:31, 2000 ms) of the run's start; under load 171-184 on spark (install suite 2026-12-30) it did not, a clock of the test's own deciding its outcome (test/AGENTS.md). Acceptance: the case's outcome depends on no order of the report and the deadline; check-signal passes with DEADLINE-MS 1. Depends: none. Claim: agent=jerry-worker workspace=.jj-ws.noindex/jb-sigclock.
