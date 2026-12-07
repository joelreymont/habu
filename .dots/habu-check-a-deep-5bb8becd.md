---
title: Check a deep type once, not at every token
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T18:35:04.915779+01:00"
---

Problem: the time to check a body grows with the square of the depth of the type it moves. In a package, `private CAST: W ( ^a -- ^^a )  8 BUFFER: B  : DEEP B W … W ;`, where each W adds one level, takes four times as long or more when the number of W doubles (from 800 on), while the same body with `CAST: W ( ^a -- ^a )` stays fast at 9000. Inferred, not traced: each token walks the whole nested type again. Acceptance: the cause is named as path:line; the time to check such a body grows in line with its tokens whatever the depth of its types; a test counts the checker's steps, not seconds, at two sizes. Depends: none. Claim: unassigned.
