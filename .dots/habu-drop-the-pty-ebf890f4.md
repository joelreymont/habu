---
title: "Drop the PTY harness's runtime argument checks"
status: open
priority: 2
issue-type: task
created-at: "2026-12-23T08:24:00.972073+01:00"
---

Problem: src/lib/pty-harness.f WATCH+ throws E-PTY-CAPACITY for an empty needle and NEVER-SEEN? for a handle out of range: runtime checks (AGENTS.md "No runtime checks") of a test author's mistake; an empty needle is simply seen at once. Acceptance: both checks gone with no new error name; the PTY suites pass. Depends: none. Claim: unassigned.
