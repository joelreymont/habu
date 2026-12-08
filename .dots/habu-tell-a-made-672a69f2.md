---
title: "Tell a made word's run quotation from a kept one"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T00:37:23.416925+01:00"
---

Problem: a word a does> definer makes is taken to keep every quotation it is given: after `: DF ( -- ) create 0 , does> ( [ -- ] -- ) drop execute ;  DF F`, `: U ( -- ) [: parse-name drop ;] F ;` is E-MISMATCH 'kept here'; with `: F ( [ -- ] -- ) execute ;` it loads. CREATED-RECORD-BUILD (src/core/checker.f) marks every quotation kept. Acceptance: U loads, and a clause that stores or returns the quotation still rejects it. Depends: the commit that gives a made word its clause's facts (e8b601dd). Claim: unassigned.
