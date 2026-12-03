---
title: "Add DECIMAL:DIV-CEIL"
status: open
priority: 2
issue-type: task
created-at: "2026-12-03T20:17:15.024400+01:00"
---

Problem: kai (dave) needs a requirement's quantity as entry x numerator / denominator rounded toward positive infinity; DECIMAL:DIV (src/lib/decimal.f :833) rounds half away from zero, so 1/3 to 0 places gives 0, and CEIL cannot recover a quotient just above a whole number. Joel 2026-12-03 named it DECIMAL:DIV-CEIL ( ^number ^number n -- ). Acceptance: DIV-CEIL gives the quotient rounded toward positive infinity to exactly n places (1/3 at 0 is 1, -1/3 at 0 is 0, an exact quotient unchanged), with DIV's limits and rejections; DIV unchanged. Depends: none. Claim: unassigned.
