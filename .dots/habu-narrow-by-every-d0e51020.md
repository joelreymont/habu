---
title: Narrow by every FILTER = and IN of a variable
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T16:33:39.958547+01:00"
---

Problem: src/lib/sparql/emit-narrow.f +FREE-FIX gives a variable a term fix only from its first FILTER = or IN, and only where no VALUES or BIND fixed it; a later = falls to a BY-TEST fix, which decides nothing on a column without values, so FILTER(?o IN ("p", "e"@en) && ?o = "p") reads a source holding only integers and tagged strings that FILTER(?o = "p" && ?o IN (...)) does not read. VAR-OUT? already applies every fix of a variable. Acceptance: each FILTER = or IN conjunct of a variable is a term fix, so both orders read the same tables, by an emit-test case of both orders; answers unchanged. Depends: none.
