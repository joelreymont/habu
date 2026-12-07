---
title: Find why mkdir took 4.5 s of a cold engine build
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T14:18:38.497472+01:00"
---

Problem: of two profiles of the same cold engine build on spark (tools/build-profile.f -- --engine, HABU_OUT in /tmp/jerry-kai/prof), OS-FILE:MKDIR took 45018 samples (about 4.5 s wall) in one and 1272 in the other; nothing explains the difference. An agent-clean was deleting millions of directories under /tmp at the time (unproven link). Acceptance: the cause named from evidence; if it lies in Habu (how the build makes its directories), fixed there. Depends: none. Claim: unassigned.
