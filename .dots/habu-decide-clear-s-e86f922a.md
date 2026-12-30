---
title: "Decide CLEAR's outcome by what Chrome wrote before its limit"
status: open
priority: 2
issue-type: task
created-at: "2026-12-30T07:56:49.516775+01:00"
---

Problem: src/lib/browser/clearance.f takes its limit after one EVENT read past the deadline, so further events Chrome wrote before the deadline are dropped, and Page.navigate's wait (REPLIED's SEND) ends at the limit even when the reply has been written; reading them all changes spec/Clearance.tla's Expire and Ends, which TLC must check. Acceptance: CLEAR's outcome never depends on whether its limit passes before or after it reads what Chrome wrote before the limit; TLC checks the changed model. Depends: TLC on the hosts again (norbert). Claim: unassigned.
