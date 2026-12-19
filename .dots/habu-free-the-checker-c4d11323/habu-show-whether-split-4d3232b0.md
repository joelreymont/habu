---
title: "Show whether split-str's quotation copy keeps its flows"
status: open
priority: 2
issue-type: task
created-at: "2026-12-19T22:28:05.633665+01:00"
---

Problem: under split-str, SPLIT-ROW replaces a quotation inside an instantiated row by a copy (one extra MK-QUOT per quotation, gdb count /var/tmp/jb-mem-split/repro/mintx.py on neubau), and E-I-QUOT files the original's saved flows on the uncopied term, so the copy joins none of them; seven shapes (run, keep, hand on, run2, fact-free and fact-stating identities, a two-quotation swap; neubau /var/tmp/jb-mem-split/repro) gave the same verdict with and without split-str. Inferred, not traced: the caller's charge also travels on the saved cap QUOT-INIT copies, and a type stating a quotation's facts bounds a returned one. Acceptance: the mechanism traced in the code (what carries a quotation's flows and facts through SPLIT-ROW's copy), and either a reproducer of a wrong verdict with its fix, or the reason no verdict can differ written beside SPLIT-ROW; inferred-cap shapes and catch/finally runners tried. Depends: none. Claim: unassigned.
