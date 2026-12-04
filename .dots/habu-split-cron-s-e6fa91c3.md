---
title: "Split CRON's fields with STR:CUT"
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T15:26:22.556188+02:00"
---

Problem: src/lib/cron.f's INDEX, HEAD and AFTER repeat STR:INDEX-OF's search and do what STR:CUT does; STR:CUT is on master but not in the installed hb, whose engine holds STR. Acceptance: ITEM, BOUNDS and FIELD-BITS split with STR:CUT, INDEX, HEAD and AFTER are gone, and cron-test passes. Depends: an installed hb that has STR:CUT. Claim: unassigned.
