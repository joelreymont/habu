---
title: Read decimal floats of any length
status: open
priority: 2
issue-type: task
created-at: "2026-12-03T23:02:06.230464+01:00"
---

Problem: the interpreter rejects a float literal whose fraction has more than 18 digits (src/habu/interpreter.f:15), so a double such as 0.0020000000000000018 can only be written as its bits (swai's closed-sketch-width tests). Acceptance: every decimal float literal, whatever its length, reads as the correctly rounded double, checked against an exact reference on random and boundary literals. Depends: none. Claim: unassigned.
