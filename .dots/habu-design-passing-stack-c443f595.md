---
title: Design passing stack cells in registers on Wasm
status: open
priority: 2
issue-type: task
created-at: "2026-12-15T22:44:18.080590+01:00"
---

Problem: Wasm T0 units are functions of one type, ctx to status, called indirectly through one table type (src/habu/t0-wasm.f near :475-512), so they cannot take or return cells in locals; once T0 words have a register entry (dot habu-measure-and-design-3cb1bcbd) Wasm passes 0 cells and pays an extra call on each entry by address. Acceptance: a design, with an adversarial review before any build, for function types per shape and results carried with the status, with the Wasm cost measured on a Wasm load. Depends: habu-measure-and-design-3cb1bcbd.
