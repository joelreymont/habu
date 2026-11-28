---
title: "Keep a union's branch relations only for their readers"
status: open
priority: 2
issue-type: task
created-at: "2026-11-28T13:41:59.141797+01:00"
---

Problem: every union keeps each branch's relation (ORIGIN-BRANCH via ITEM-BRANCHES) until the compile ends, though only OPTIONAL's per-branch join, per-branch grouping and walks read them; at the 512-branch union that is about 359 KB of the 1 MiB a compile may map. A union over 400 sources of one table maps 1,425,408 B for a 47-character query. A branch a keyed union merges into another's arm still counts a read toward the 512 limit, since its records stay held, which keeps join and driven below their sizes on master cb2ef102. Acceptance: a union none of those reads keeps no branch relation past its fold; a merged branch counts no read; every compile of a query of up to 16,384 characters maps at most 1 MiB on a description with 100 and with 400 sources on one table, keyed unions in several runs included; TEST-HEAVY's union family's compile peak falls by that share, join and driven accept at least their sizes on cb2ef102, and statements are unchanged. Depends: none.
