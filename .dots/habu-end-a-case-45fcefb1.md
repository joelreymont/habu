---
title: End a case or MATCH whose arms all left as dead
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T14:20:21.948875+01:00"
---

Problem: DO-ENDOF's LAND resets DEAD to 0 and CLOSE-MATCH / DO-ENDCASE never set it back when no arm arrived live, so a case or MATCH whose arms all end in exit or (since 3acc07d1) a tail call is followed by an unreachable TO-PASS and ret (8 dead bytes each; review of 3acc07d1, e.g. : M1 ( option<n> -- n ) MATCH option none OF 42 MAG ENDOF some OF MAG ENDOF ;MATCH ;). Acceptance: a case or MATCH none of whose arms arrives live leaves DEAD set, so nothing is emitted after it; a code-dump test with a MATCH arm tail; the 9351 programs identical. Depends: none.
