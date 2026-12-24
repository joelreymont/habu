---
title: "Run every Zen-free text check in lean-habu's default check"
status: open
priority: 2
issue-type: task
created-at: "2026-12-24T05:28:56.801394+01:00"
---

Problem: lean-habu test/check.sh without --qualify-zen never runs check-exact-write.sh, check-tx-unwind.sh or check-compaction-step.sh (only check-transaction-image.sh reaches check-exact-write.sh, with ZEN_PHYSICAL_WRITE_HABU, check.sh:278), so the candidate check docs/bootstrap.md prescribes does not compare WRITE-SEALED, WRITE-PAGE and APPEND-PAGE with their emitters (found by the page-write review). Acceptance: every lean-habu script that needs no Zen checkout runs in check.sh's default loop (check.sh:238-241) and passes against Habu master. Depends: none. Claim: unassigned.
