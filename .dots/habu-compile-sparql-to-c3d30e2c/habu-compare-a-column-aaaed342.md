---
title: Compare a column through its digest
status: closed
priority: 2
issue-type: task
created-at: "2026-12-02T14:24:56.282066+01:00"
closed-at: "2026-12-02T18:58:45.552426+01:00"
---

Problem: an equality of a column with a constant compiles to col = c, which an index on a digest of the column cannot serve; Zen indexes long texts only by md5 (zen sql/schema.sql quad_pt), so ?f rdf:object "..." reads Zen's whole quad table (29 ms on the sized fixture; 25.6 ms through VALUES or BIND). Acceptance: a column slot's or cols entry's optional "digest": f (the name Joel chose, 2026-12-02), f a SQL function with f(x) = f(y) wherever x = y, makes every equality of the column with a constant, written as a pattern, through VALUES or BIND, or as a FILTER, also compare f(col) = f(value); a merged (COALESCE) binding compares none; answers unchanged; an empty or non-string digest rejected at load; every compile stays within 1 MiB. Depends: none.
