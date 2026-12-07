---
title: "Test that a created word's facts name no created effect"
status: open
priority: 2
issue-type: task
created-at: "2026-11-07T11:58:19.980855+02:00"
---

Problem: nothing tests that a created word's facts describe that word alone. A word a does> definer makes at top level once stored its definer's created effect as its own, and so did a plain word that read it. Now `: MK ( -- ) create 0 , does> ( -- ^n ) ; MK P : P@ ( -- n ) P @ ;` stores `( -- ^n )` for P and `( -- n )` for P@, and only MK's text has `creates-effect ( -- ^n )`, but no file under test/ checks for that tag, so a change to how the checker hands a wrapper its definer's effect (src/core/checker.f WRAP-TAKE :13531, used at :20193) can bring the false text back. Such a text makes the checker take a word that creates nothing for a definer. Acceptance: a test through the real load path reads the stored facts text of P and P@ and finds no creates-effect, finds it on MK and on a straight-line wrapper of MK, and does so for a build's objects, cold and warm, as well as in a session. Depends: none. Claim: unassigned.
