---
title: "Find why clearance's LATE case fails in the full suite"
status: active
priority: 2
issue-type: task
created-at: "2026-12-17T12:24:22.822274+01:00"
---

Problem: on a host whose CPUs are starved (load 120-180 on spark's 20), Chrome takes over 5 s to launch and over 1.6 s to navigate to a local page; CLEARANCE:CLEAR bounds each command Chrome alone answers by COMMAND-MS (5000 ms, src/lib/browser/clearance.f), so it throws E-FS-TIMEOUT for a slow Chrome as for a hung one (a live CLEAR at load 179 on 12-17, and clearance cases with 20 s limits under CPU burners), and the clearance suite's LATE case fails since its 1 s navigation limit and 3 s launch margin race the CPU (hunt 12-17, /tmp/stuart/late-hunt/runs). Acceptance: COMMAND-MS bounds a hung Chrome only, long enough for a starved host's; LATE's success path has a ceiling a starved host meets; the clearance suite passes under the hunt's CPU burners. Depends: none. Claim: agent=worker workspace=.jj-ws.noindex/late-fix.
