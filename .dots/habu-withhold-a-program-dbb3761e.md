---
title: "Withhold a program definer's call of a rejected word"
status: open
priority: 2
issue-type: task
created-at: "2026-12-13T18:28:35.697193+01:00"
---

Problem: in a check of several errors, a definer the program itself loads (define-word with EFFECT:CALL, defined in the checked file or a file it requires) that calls a word the check rejected reports that word E-UNDEFINED and stops the check, so later errors go unreported (probes /tmp/phil-cascade-rev/probe/p15-own-definer.f, p16-parsing-definer.f, p17-lib-definer.f; base c5dbd8fe and the withheld-word fix alike). check-run.f GO turns the multi-error flag off at OWN, where such a routine runs (t0.f OWN-TEST prologue), so TOP-REJECTED, RECOVERY-RECORD? and LIVE-BIND's recovery bind answer nothing and the call falls to UNDEFINED-NAME; engine-carried definers such as FSM:DEFINE run as a RUN step with the flag on and are withheld quietly. The fix changes check-run's rule for OWN ('a rejection throws and a word that catches it owns it, as in the load'). No consumer defines an EFFECT:CALL definer today (Tender and Zen searched 2026-12-13). Acceptance: such a call reports only the rejected word's own error and the check reads on; the probes as check-run-test.f cases. Depends: habu-report-a-call-26e12465. Claim: unassigned.
