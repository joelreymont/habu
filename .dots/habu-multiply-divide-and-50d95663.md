---
title: Multiply, divide and round DECIMAL numbers
status: open
priority: 2
issue-type: task
created-at: "2026-12-01T10:13:39.669650+01:00"
---

Problem: kai prices orders as SAP does (kai docs/core.md "Pricing"): amount = base x rate, a rate per n units, amounts rounded to the currency's places half away from zero; DECIMAL (src/lib/decimal.f) only adds and compares. Request: dave for kai, /tmp/dave-habu-decimal-date.md. Acceptance: exact multiply (scale = sum of scales), divide to n places and round to n places, both half away from zero, checked by properties against digit arithmetic in the test; Joel 2026-12-01 named them DECIMAL:MUL ( ^number ^number -- ), DECIMAL:DIV ( ^number ^number n -- ) and DECIMAL:ROUND ( ^number n -- ); the result goes into the first number as ADD's does, a rounded result has exactly n places, and dividing by zero throws. Depends: none.
