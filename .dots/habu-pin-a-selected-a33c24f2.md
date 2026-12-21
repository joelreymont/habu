---
title: "Pin a selected handle's map without reaching it"
status: open
priority: 2
issue-type: task
created-at: "2026-12-21T02:05:19.783338+01:00"
---

Problem: src/lib/db.f PIN (:2549) runs TAKE-MAP, whose EXTENT? branch (:616) REACHes COMMITTED-END, then tests MAP?. After OPEN-SELECTED-MODE's or OPEN-WRITE's open, ADMIT-ROOT's root-page read has already attached the handle's map and grown it as far as GROW allows (the premise 'Open a reader without PIN-OWN' rested on), so the reach and the test change nothing, and TAKE-MAP's EXTENT? branch serves only PIN. spec/README.md's Map row (:2557) says PIN REACHes. Acceptance: PIN keeps the handle's map with no TAKE-MAP; what only PIN's reach used is deleted; spec/Db.tla and its README state what PIN does, TLC checked through norbert if the machine changes; the db tests pass. Depends: none. Claim: unassigned.
