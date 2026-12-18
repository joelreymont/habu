---
title: "Hold a run of a layout's cells as one term"
status: open
priority: 2
issue-type: task
created-at: "2026-12-18T19:13:09.488363+01:00"
---

Problem: a structure with a BUFFER of N bytes costs N/8 parameters and 2N/8 push nodes per unit that builds its MAKE or UNMAKE row or renders its facts text (st4096.f: 512 parameters, 1024 push nodes in each of four units; /tmp/jerry-bugs/jb-mem-bufmint/mint4096.tsv). Both rules behind it work as written: MAKE takes ceil(N / CELL) values of type n per BUFFER (docs/forth.md near :517, structure-make.f SM-FIELD-ROOTS+), and a layout value of known width W stands in a row as W hidden physical field terms (checker.f near :178, HIDDEN-OF, LAYOUT-PUSH-FIELDS, TFC-PAY-ROW); the facts render re-expands the folded value (E-INST-CELL). Acceptance: a design settling how a row holds a run of like cells (one term with a width, or another form) together with the per-token mints of large definitions (measurement lane jb-mem-mints), then its lanes: st64, st4096 and st8192 mint counts constant in the buffer's size; no verdict or rejection text changes. Depends: the jb-mem-mints measurement. Claim: unassigned.
