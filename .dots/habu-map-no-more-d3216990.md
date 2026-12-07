---
title: Map no more when an arena asks for less
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T16:23:18.968682+01:00"
---

Problem: src/lib/arena.f BUMP maps a request of ALONE-FROM bytes or more alone, or grows the chain by up to 64 KiB, by whether the newest chunk has a record's room left; which maps less alternates with what is asked next, so a program that asks for less can map more: a 96-byte shift costs 32 KiB in src/lib/sparql/emit-test.f's 400 cols k=171, and changes that save memory raise some compile's peak. Acceptance: an arena's mapped bytes rise by at most one 16 KiB granule when its demand shifts by less than one; no arena user maps more or runs slower by measurement; chunks stay at most 64 KiB. Depends: none.
