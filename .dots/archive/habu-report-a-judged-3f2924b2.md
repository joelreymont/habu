---
title: Report a judged token fault at --verify-only
status: closed
priority: 2
issue-type: task
created-at: "2026-12-15T22:25:02.103973+01:00"
closed-at: "2027-01-01T21:18:04.626782+01:00"
---

Problem: src/core/check-walk.f UNJUDGED-VERDICT certifies every unjudged walk but an RCOMPILE refusal, while checker.f judges an `is` whose target names no deferred word (IS-TARGET-FAIL) and a tick of a scoped entry (UNSAFE) as judged failures, so `TRUSTED: X ( -- ) [: ;] is pzz-nosuch ;` and `TRUSTED: X ( -- xt ) ['] C2-MEM:WITH-READ ;` pass --verify-only and --all-errors (rc 0) where --load rejects them (E-T0-DEFER, E-UNDEFINED); found by a review of the TRUSTED: change, same on master. Acceptance: both are refused by --verify-only and --all-errors under the code --load gives, with a test each; docs/forth.md's TRUSTED: passage no longer lists them as rejected by the load alone. Depends: none. Claim: unassigned.
