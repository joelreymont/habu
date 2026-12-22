---
title: Put every number in the package NUMBER
status: active
priority: 2
issue-type: task
created-at: "2026-12-22T20:39:40.661951+01:00"
---

Problem: Habu's numbers live in two packages whose names mislead: DECIMAL (src/lib/decimal.f) also reads and holds whole numbers, and NUM (src/lib/num-types.f, num-arithmetic.f) holds only byte lengths, counts and positions. Joel, 2026-12-22: 'numbers should be in the NUMBER package'. Acceptance: package NUMBER holds the words of both, DECIMAL and NUM are gone with no alias, and Habu's suites, Tender's, Zen's and the other users' on main (SAP, dots, kiba, SolidWorksAI, maki, kaji) load with it before it is installed; NUMBER:TEXT turns a number as a person wrote it (0,03; 1.234,50) into plain text and gives none for one that reads two ways (1,234). Depends: none. Claim: agent=kevin workspace=.jj-ws.noindex/kevin-number.
