---
title: "CLEAR names the site's silence"
status: active
priority: 2
issue-type: task
created-at: "2026-12-17T12:24:22.467265+01:00"
---

Problem: CLEARANCE:CLEAR (src/lib/browser/clearance.f) throws E-FS-TIMEOUT both when the site gives Chrome no answer by the limit and when Chrome answers no command within COMMAND-MS, so a caller holds a hung Chrome as a slow site (the review of Tender d56e35ca reproduced it with a Chrome that only sleeps); CLEAR's comment says a fault of Chrome's throws its CHROME code. Acceptance: the site's silence throws a CLEARANCE code of its own; a Chrome that answers nothing still throws E-FS-TIMEOUT; a stand-in route that never answers shows it. Depends: none. Claim: agent=worker workspace=.jj-ws.noindex/clr-silent.
