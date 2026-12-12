---
title: State the width variance a quotation type allows
status: open
priority: 2
issue-type: task
created-at: "2026-12-12T05:26:51.985183+01:00"
---

Problem: docs/forth.md 'Integer widening' (near :1530) allows widening only at a stack cell's top level, in a by-value family argument, in an input or coercion position; but the checker accepts a narrower output inside a quotation type (`[ -- u8 ]` where `[ -- u16 ]` is expected) and a wider width where a quotation's input expects a narrower one (variance), and test/quotation-facts-test.f's WIDTH rule now models that. Acceptance: whether that variance is sound shown from what a cell holds at run time; if sound, docs/forth.md states it with an accepted and a rejected example and a test pins each; if not, stop and report (a rejection the installed engine does not give needs Joel). Depends: none.
