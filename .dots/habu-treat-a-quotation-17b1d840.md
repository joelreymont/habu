---
title: "Treat a quotation's literal fact at a join as a plain literal's"
status: open
priority: 2
issue-type: task
created-at: "2026-12-12T06:03:46.798787+01:00"
---

Problem: where two quotations meet at a join or a loop's start, the joined type keeps the first branch's literal fact (CP-LIT) and drops the second's, so `if [: 400 ;] else [: 3 ;] then execute` into a u8 output is rejected while `if [: 3 ;] else [: 400 ;] then execute` loads (and ?do loops the same), where plain literals drop the fact at both (`if 5 else 300 then U8C` loads, pinned). Acceptance: the verdict does not depend on branch order: a joined quotation keeps a literal fact exactly as a joined plain literal does; a test for both orders in test/diag-position-test.f; the 9351 checker programs keep every verdict. Depends: none.
