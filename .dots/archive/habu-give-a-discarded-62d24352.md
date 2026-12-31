---
title: "Give a discarded request's journal input back"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-31T14:45:53.282540+01:00"
closed-at: "2026-12-31T14:45:53.293722+01:00"
---

Problem (phil, Zen): src/lib/net/model.f UNPREPARE leaves the journal input JOURNAL-DONE mapped, 53 KB on average for each open call, until the next build, though PARTS-RESET says it discards the prepared request. Acceptance: a discarded request holds no journal input. Depends: none. Claim: unassigned.
