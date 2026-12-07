---
title: "Sort a sliced query's rows once"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T19:55:52.720546+01:00"
---

Problem: after 'Sort a LIMIT's solutions by a top-N sort', a sliced query still sorts by q.i and r.n where nothing joins after the slice, and a sub-select's ORDER BY without a slice still marks its keys read. Acceptance: such statements sort once and a sub-select's unsliced ORDER BY reads nothing; answers unchanged. Depends: cc63bdc0.
