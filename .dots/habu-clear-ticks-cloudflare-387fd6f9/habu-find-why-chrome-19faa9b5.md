---
title: "Find why Chrome's close and CLEAR's steps stall under load"
status: active
priority: 2
issue-type: task
created-at: "2026-12-17T13:32:15.028394+01:00"
---

Problem: the clearance suite's HELD, STANDS and QUIET bound CLEAR's answer by LIMIT-MS plus CLOSE-MS from their page's request, and CRASH and UNSENT by LIMIT-MS, so each counts CHROME:CLOSE, whose time on a loaded host has no bound: Chrome's exit and the profile's removal wait on ext4's journal, and at load ~300 on the CPU, 4.9-19.1 s (hunt 12-17, /tmp/stuart/close-hunt/runs/). The outcome already shows which path CLEAR took: held and E-SILENT come only at the deadline, E-COMMAND only on the event. Acceptance: no clearance case asserts a wall-clock bound that includes Chrome's close; the suite passes under 100 CPU burners. Depends: habu-find-why-a-34dec3fc. Claim: agent=worker workspace=.jj-ws.noindex/bound-fix.
