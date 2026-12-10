---
title: Load every generated Unicode table without interpreting
status: active
priority: 2
issue-type: task
created-at: "2026-12-10T22:49:10.725494+01:00"
---

Problem: decompose-data.f, case-data.f, script-data.f, class-data.f and compose-data.f in src/lib/unicode build one interpreted call per entry at load (about 101, 52, 28, 23 and 20 ms loaded alone against 4 ms for an empty program), the cost simple-fold-data.f's FOLDS loader removed; FOLDS is private to that file. Acceptance: one public loader in UNICODE-TABLE reads every generated table's entries as raw tokens; each generator emits it; every table's cells are identical before and after; each loads in near an empty program's time. Depends: none. Claim: agent=worker workspace=.jj-ws.noindex/table-load.
