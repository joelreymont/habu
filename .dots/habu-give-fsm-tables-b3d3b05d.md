---
title: Give FSM tables an action column
status: open
priority: 2
issue-type: task
created-at: "2026-12-18T11:47:28.296262+01:00"
---

Problem: ClearanceTable.tla and Habu's other *Table.tla modules hold state, input and next only, so Clearance's Move restates STAGES by hand, ClearanceFollows checks next states only, and action facts such as TickOnce are tied to no code (Fable review 2026-12-18); removing SPEND-TRY from REQUEST's not-now line in src/lib/scrape/run.f passes the TABLE test, every ASSUME and every ScrapeHalt property (norbert 2026-12-18). Acceptance: a design settles whether the generated tables carry each line's action and how specs read it; then the specs that restate tables by hand read them. Depends: none. Claim: unassigned.
