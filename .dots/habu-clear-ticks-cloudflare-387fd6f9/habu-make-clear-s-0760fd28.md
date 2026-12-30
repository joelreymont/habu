---
title: "Make CLEAR's look timing a named machine"
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T17:04:48.142207+01:00"
---

Problem: src/lib/browser/clearance.f STEP decides between waiting and looking through a timer and a stage read back: STATE-LOOK is set in LOOK and in GO and tested in WAIT and DUE? (norbert's TLC review, 2026-12-17), and after EVENT answers false STEP tests for refused to move expired, as WAIT does to wait none. These are the state-machine signs, so no one place shows every outcome. Looks also run in waiting, refused, ticked and decided, whose box line moves nothing, each sending up to five commands per frame (feature review, 2026-12-17); once the look's timing is a cue, the table can say which stages look. Acceptance: EVENT's false is a quiet cue in STAGES (refused moves on it to refused, every other stage stays), expiry comes only from LIMIT's deadline check, and spec/Clearance.tla models Event's third branch and the ClearWait mutant to match, checked by TLC on norbert's yes. Depends: none. Claim: unassigned.
