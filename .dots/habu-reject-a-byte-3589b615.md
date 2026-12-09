---
title: Reject a byte pointer to a made word that stores a cell
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T01:13:44.651447+01:00"
---

Problem: once a made word's record is its clause's checked rows (672a69f2), after `: DF ( -- ) create 0 , does> ( ^a -- ) drop dup @ swap ! ;  DF F`, `: U ( ^u8 -- ) F ;` loads, though F reads and writes a whole cell through the byte pointer; `: F ( ^a -- ) dup @ swap ! ;` makes U E-MISMATCH. Cause: MEM-NARROW? (src/core/checker.f) ignores the stored-size mark on a RAW variable, and a made word's variables are RAW (programs /tmp/jerry-mkq2/q/l3c.f, l3m.f). Acceptance: U is rejected as with the colon word, by load and check; a created cell read at any width still loads. Depends: 672a69f2. Claim: unassigned.
