---
title: "State CLEAR's timeouts and refusals on the throw"
status: active
priority: 2
issue-type: task
created-at: "2026-12-17T12:04:27.172067+01:00"
---

Problem: src/lib/browser/chrome.f SILENT (through FAULT) and clearance.f REFUSED and LATE log an error line and throw, but their callers catch these to go on (Tender holds a clearing Chrome got no answer for, or could not load), which forth-card section 6 says is stated on the throw and not logged: every slow or refused site writes an error line. Acceptance: those throws carry their reason with REASON:STOP and log nothing; a failure no caller goes on from (a command's error, a crash, a detach, an unstated answer) is still logged. Depends: none. Claim: agent=worker workspace=.jj-ws.noindex/clr-quiet.
