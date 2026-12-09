---
title: "Write a statement's SQL whatever the addresses"
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T00:34:19.418232+01:00"
---

Problem: the same SPARQL compiled by the same tree writes different SQL when only the arena record grows 8 bytes (src/lib/arena.f; afix's control engine): CTE names swap and a result line moves in 4 emit-test statements, so some compile choice orders by an address or a hash slot. Acceptance: every compile writes the same SQL whatever memory layout the engine gives it, shown by the corpus and test dumps identical under master's engine and one with a padded arena record; the choice found orders by a key of the query. Depends: none.
