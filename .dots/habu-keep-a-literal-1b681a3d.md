---
title: "Keep a literal's fit through joined quotations"
status: open
priority: 2
issue-type: task
created-at: "2027-01-01T08:13:51.189030+01:00"
---

Problem: two quotations that each fit a type alone do not once an if joins them: with TAKE ( [ -- u16 ] -- n ), [: 300 ;] TAKE loads and if [: 7 ;] else [: 300 ;] then TAKE is rejected, E-MISMATCH, found [ -- n ]; if 7 else 300 then as a u16 loads. The join of two quotation types drops what each result's literal proves. hb --check, which does not run what it skips, can so differ from the load on such a line. Acceptance: the joined pair fits where both arms fit, a joined pair with an arm that does not fit is still rejected, a test for each. Depends: none. Claim: unassigned.
