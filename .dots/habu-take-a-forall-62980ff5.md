---
title: "Take a forall quotation in an IF's first arm"
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T20:27:36.297020+01:00"
---

Problem: HOLDQ takes a forall cb in an ELSE arm (/tmp/rv-forall/r6/a/a0-d.f accepted) but rejects it with E-MISMATCH ('stack holds ... forall<a,...>') in the first arm of the same IF (/tmp/rv-forall/r6/a/ra0-d.f); master does the same. Acceptance: ra0-d.f gets a0-d.f's verdict; root cause named in the commit. Depends: none. Claim: unassigned.
