---
title: Admit a quotation over a pointer to a wide type
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T20:59:19.661884+01:00"
---

Problem: the checker rejects a generic word whose effect takes [ ^t -- ] when t binds to a type of more than one cell: E-MISMATCH 't in WITH's effect is one cell; row is 2 cells', though ^row is one cell (reproducer: a package with STRUCTURE tbl<t> OPAQUE and : WITH ( ^tbl<t> n [ ^t -- ] -- bool ), called with tbl<row> where row has two n fields). vector.f's AT ( ^vector<t> n -- ^t ) admits the same t. Acceptance: such a call checks and runs; a checker test with a two-cell t passes and fails before the fix. Depends: none. Claim: unassigned.
