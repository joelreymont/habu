---
title: "Keep a typed local's type inside a quotation after catch"
status: open
priority: 2
issue-type: task
created-at: "2026-11-29T05:49:34.119108+01:00"
---

Problem: a typed local bound on a catch's success arm (after code 0<> if code throw then) is accepted, but a quotation that reads it is rejected with E-STALE-READ found stale<t> (/tmp/tim-stale-repro.f; read directly it is accepted). Acceptance: a typed local reads as its declared type in every quotation, and test/catch-stale-suite.f holds the case. Depends: none. Claim: unassigned.
