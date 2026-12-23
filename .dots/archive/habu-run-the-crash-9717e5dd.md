---
title: Run the crash suite in the full suite
status: closed
priority: 2
issue-type: task
created-at: "2026-12-23T20:18:57.196635+01:00"
closed-at: "2026-12-23T20:27:07.000000+01:00"
close-reason: "Run the crash suite in every full run"
---

Problem: test/gate-stdlib-lib.f:200-205 runs the memory-fault suite only when CI is true or the suite is named, saying "CI retains full coverage"; Habu has no CI (no .github workflows), so the full suite never runs its crash cases. Acceptance: the full suite runs memory-fault on every host; whatever made it opt-in (find it: core dumps, crash reporters, time) is fixed at its cause, never by skipping; the comment goes. Depends: none. Claim: unassigned.
