---
title: Find why mkdir took 4.5 s of a cold engine build
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T14:18:38.497472+01:00"
---

Problem: two profiles of the same cold engine build on spark (tools/build-profile.f -- --engine, HABU_OUT in /tmp/jerry-kai/prof) spent most of their wall time blocked in open(2) (OS-FILE:OPEN-ERRNO from FS:OPEN-CANDIDATE, FS:RESERVE-IN and FS:STAGE-CACHED: 71090 of 215992 samples in one run, 31798 of 128132 in the other) and mkdir(2) (FS:MKDIR-ONE from FS:MAKE-DIRS: 45294 samples in one run, 1272 in the other), against about 7 s of CPU. At the time an agent-clean was deleting millions of directories under /tmp on the same filesystem, and the suite runner, profiled then, waited in __jbd2_log_wait_for_space (unproven link). Acceptance: the cause named from evidence, measured again once nothing else churns that filesystem; if it lies in Habu (what the build opens and makes, and where), fixed there. Depends: none. Claim: unassigned.
