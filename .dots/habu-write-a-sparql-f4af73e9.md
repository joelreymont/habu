---
title: Write a SPARQL IN list once
status: open
priority: 2
issue-type: task
created-at: "2026-12-05T01:28:39.195277+01:00"
---

Problem: src/lib/sparql/emit-filter.f +TEST writes an IN of IRIs on a native binding with no key twice: +CONJUNCTS writes the test coalesce((col IN (...)),false), and +IMPLIED's +IN-FIXED adds +FIXED-OR, an OR of col = in(c) per member, that states the same test. A VALUES block becomes such an IN (emit-item.f IN-FILTER). PostgreSQL plans each OR arm at about 43 us: Zen corpus record 2111 (185 members) plans three times slower than with the list written once. Acceptance: such an IN is written once, as one IN list; the corpus records with such a list keep their answers and plan as fast as with one list. Depends: none.
