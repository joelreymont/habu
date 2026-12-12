---
title: Find why the checker rejects model-safe generated programs
status: open
priority: 2
issue-type: task
created-at: "2026-12-12T04:41:07.184141+01:00"
---

Problem: of the 3160 programs test/quotation-facts-test.f's model calls safe in the 9351 checker programs (/tmp/jb-hold/dumps d7, d11, d23), master (1c224f71) rejects 388 (/tmp/jerry-bugs/safe-rejected.txt: 245 'does more than the type that keeps it states', 80 'the type that keeps this quotation hands it a quotation its input type does not allow', 31 'passed as', the rest width or call mismatches). Acceptance: every one of the 388 assigned to a root cause (path:line and the smallest program showing it); each cause either a dot of its own (a false rejection to fix), or shown to be a rule docs/forth.md states (the model then corrected), or the model shown wrong for that program (corrected). Depends: none.
