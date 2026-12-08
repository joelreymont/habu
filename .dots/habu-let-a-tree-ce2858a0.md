---
title: "Let a tree word take a dropped primitive's name"
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T14:58:03.754961+01:00"
---

Problem: an engine build of a tree that drops a primitive from src/habu/prims.f and defines a word of its name in a start-up file stops at E-DUPLICATE-DEFINITION (src/core/checker.f:17486 DUPLICATE?), while the same tree without the definition stops at E-UNDEFINED at the first caller: the running engine's primitive is taken for the name yet not found by lookup. Reproducer: workspace .jj-ws.noindex/jerry-flt-stage (num-parse dropped, defined at src/core/numeral.f:166) built by /tmp/jerry-kai/flt2/c1-hb with tools/hb-build.f -- --engine. Acceptance: the cause is found and fixed, so a primitive can become a word of the same name in one build route that docs/bootstrap.md states. Depends: none.
