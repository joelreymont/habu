---
title: "Keep a checker table's unfilled capacity off resident pages"
status: open
priority: 2
issue-type: task
created-at: "2026-12-18T10:39:58.718734+01:00"
---

Problem: five checker tables are made resident at their whole capacity in every load though they hold far less (census /tmp/carl-tcen/tables.tsv on spark, installed hb 3dc24169 on neubau): UIX-BKT 1024 kB (src/core/checker.f:17590, load factor at most 0.5), CHX-BKT 512 kB (:18391, 25% used), ENTRY-SLOTS 1024 kB (:22108, 67% used), LM 256 kB (:17149, 9 kB live) and HIDX's bucket plane 512 kB (:16686): about 3.3 MB of a Tender test process's 31.6 MB of tables. Acceptance: each of these tables' resident bytes follow what it holds, measured by --memory-profile on test/secrets-start-test.f's load against the installed hb, with what each answers unchanged. Depends: none. Claim: unassigned.
