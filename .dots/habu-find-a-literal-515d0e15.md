---
title: Find a literal zero divisor past a copy
status: open
priority: 2
issue-type: task
created-at: "2027-01-01T20:52:42.894159+01:00"
---

Problem: : L ( n -- ) drop ; : X ( n -- n ) dup L 7 swap / ; : USE ( -- n ) 0 X ; loads, and USE answers 0; without dup L the same divisor is E-DIV-ZERO, so the copy loses that X divides by its input. Acceptance: the program is E-DIV-ZERO at its 0, with a case beside E-DIV-ZERO's others, or the reason it cannot be told stands in the card's row. Depends: none. Claim: unassigned.
