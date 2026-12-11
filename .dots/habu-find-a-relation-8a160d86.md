---
title: "Answer whether a SELECT expression raises once per SELECT"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T11:30:45.867989+01:00"
---

Problem: LATER-READS (src/lib/sparql/emit-alias.f:687), called once per SELECT expression's extend (:910), calls FENCE-ITEM (:616), which at a top level with no items calls SELECT-RAISES? (:521); that walks every SELECT expression and builds a SEEN layer over r's bindings for each (RAISES-OVER? :481, RAISES? :444, LOOKUP), so a SELECT of n expressions costs n squared lookups over a list of n bindings: emit-test's "past MOST at the expression SELECT names, not the query" (emit-test.f:2724) makes 334,068 of emit-test's 339,800 lookups over lists past 16, longest 508 (hunt bwk, /tmp/carl-bwk/run3.out). Acceptance: a SELECT of n expressions makes lookups that grow no faster than n (counted at two sizes); statements byte-identical; no compile peak up. Depends: none.
