---
title: Find a type family without walking them all
status: open
priority: 2
issue-type: task
created-at: "2027-01-02T07:09:25.658291+01:00"
---

Problem: TF-CTOR-PRIV-FIND and the address-field scan (src/core/type-family.f) walk every family and field the engine declares, so a STRUCTURE added to the engine slows every program: 1.12M instructions on the load of src/lib/net/http.f for one. Acceptance: the cost of a lookup does not grow with the families declared. Depends: none. Claim: unassigned.
