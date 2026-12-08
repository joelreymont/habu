---
title: Find why model-test fails once under load
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T20:38:32.837688+01:00"
---

Problem: src/lib/net/model-test.f failed once in the suite on master 2390d687 with the installed hb (tree-9aj9ad1o, a534e525): TFAIL assert #21616, expected true got false, after the suite waited on it 13,695 ms (WAIT lines; spark loaded by other agents); the same source passed in the next run. Its log is gone; the run was a full test/run.f under load, so the cause is likely a deadline or timing assumption in a model-call case (recent: b5e669dc send start, 0ab9cbb1 settle at the stream's last event, 5e788ca1 shared flex state). Acceptance: the case behind assert 21616 named; its cause found and fixed; model-test passes 20 runs in a row while spark is loaded (as many suites as cores). Depends: none.
