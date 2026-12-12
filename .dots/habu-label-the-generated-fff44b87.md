---
title: Label the generated programs the choice cap leaves unknown
status: open
priority: 2
issue-type: task
created-at: "2026-12-12T05:26:51.998792+01:00"
---

Problem: test/quotation-facts-test.f's model gives 43 of the 9000 dumped programs (seeds 7, 11, 23) no label since its stricter rules explore more paths than CHOICES-CAP (10) allows, so 20 programs' reader-escape checks no longer run. Acceptance: every dumped program labelled again (the model explores without a fixed cap, or prunes paths that cannot change a label, shown); the escape checks back; labels of programs master accepts unchanged; the prop suite's time stays within its present budget or the cost is reported. Depends: none.
