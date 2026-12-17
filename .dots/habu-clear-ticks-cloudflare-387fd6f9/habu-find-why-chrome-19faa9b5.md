---
title: "Find why Chrome's close and CLEAR's steps stall under load"
status: active
priority: 2
issue-type: task
created-at: "2026-12-17T13:32:15.028394+01:00"
---

Problem: under 100 CPU burners (load 127-335) CHROME:CLOSE took 4.9-19.1 s in the clearance suite's STANDS case, past the test's CLOSE-MS 6000 bound, and in one TICKED run 15.4 s passed inside hb between two adjacent statements after Page.navigate's reply (hunt 12-17, /tmp/stuart/look-hunt/runs/); neither is explained. Acceptance: a reported, evidenced cause of each, saying whether the process waited to run or blocked, and on what. Depends: none. Claim: agent=worker workspace=.jj-ws.noindex/close-hunt.
