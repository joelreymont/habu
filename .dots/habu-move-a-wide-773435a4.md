---
title: "Move a wide field's cells without reaching under them"
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T02:20:49.215548+01:00"
---

Problem: src/habu/t0.f GET-CELLS and SET-CELLS (~:3480-3495), which compile a generated getter's and setter's body, reach each cell through DEEP and NIP-CELLS, the per-cell stack shuffle DO-FETCH and DO-STORE drop in wqylzuuz ("Move a wide value without shifting the stack": take the address once, TAKE-BASE, move each cell straight; /home/joel/carl-briefs/zen-load/rcopy2b-report.txt). Acceptance: a w-cell getter and setter move each cell with one load or store off one base, as DO-FETCH and DO-STORE do; native-wide-mem and the structure suites pass on arm64, x86-64 and Wasm; no corpus case slower past 1 in 10,000. Depends: wqylzuuz landed. Claim: unassigned.
