---
title: Open the selected pair with one word
status: open
priority: 2
issue-type: task
created-at: "2026-12-21T02:05:19.807646+01:00"
---

Problem: src/lib/db.f:2593 OPEN-SELECTED is ': OPEN-SELECTED ( ^session -- n ) OPEN-SELECTED-MODE ;', a second name whose one Habu caller is ESTIMATE (:3088, rendered from lean-habu); Zen spec/native-frame-lifetime.py:144 pins it. Acceptance: ESTIMATE's render calls OPEN-SELECTED-MODE, OPEN-SELECTED is deleted, lean-habu's docs, checks and pins name no OPEN-SELECTED, and Zen pins accept both forms before the next install. Depends: none. Claim: unassigned.
