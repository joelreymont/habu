---
title: "Make CLEAR's look timing a named machine"
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T17:04:48.142207+01:00"
---

Problem: src/lib/browser/clearance.f STEP decides between waiting, looking and expiring through a flag and a timer read back: STATE-LOOK is set in LOOK and in CLEAR's setup, tested in WAIT and DUE?, and after EVENT answers false STEP reads the look timer again to choose between doing nothing and expired (norbert's TLC review, 2026-12-17). These are the state-machine signs, so no one place shows every outcome. Looks also run in waiting, refused, ticked and decided, whose box line moves nothing, each sending up to five commands per frame (feature review, 2026-12-17); once the look's timing is a cue, the table can say which stages look. And a frame's crash or detach already queued when a look is due still gets that look's commands, which on a crashed frame wait out COMMAND-MS: the queued events run before a due look. Acceptance: EVENT's false is a quiet cue in STAGES (refused moves on it to refused, every other stage stays), expiry comes only from STEP's deadline check, the read-back is gone, events already queued run before a due look, and spec/Clearance.tla drops Wait0 and models Event's third branch and the ClearWait mutant to match, checked by TLC on norbert's yes. Depends: habu-model-clear-s-7a1b3a20. Claim: unassigned.
