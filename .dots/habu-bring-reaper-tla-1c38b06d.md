---
title: "Bring Reaper.tla's blocked signals up to the code"
status: open
priority: 2
issue-type: task
created-at: "2026-12-21T13:46:03.608701+01:00"
---

Problem: spec/Reaper.tla and spec/README.md say the reaper blocks SIGHUP and the stop signals, but REAPER-REQUEST (src/lib/process-reaper.f) now also applies BLOCK-ENDS (lane jb-citecheck2's finding), so the spec's text, and perhaps its model, lag the code. Acceptance: the spec says which signals the reaper blocks as the code does; if the model must change, the change goes to norbert as a TLC request. Depends: none. Claim: unassigned.
