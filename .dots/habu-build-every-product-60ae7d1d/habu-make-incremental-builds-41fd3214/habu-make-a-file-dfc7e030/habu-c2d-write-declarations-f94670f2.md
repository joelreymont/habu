---
title: Write the facts of constants, variables and created cells
status: closed
priority: 2
issue-type: task
created-at: "2026-11-06T20:16:59.603881+02:00"
closed-at: "2026-12-08T10:02:40.843377+01:00"
close-reason: no one shown to meet it
---

Problem: a constant, variable or created cell defined in a session has no facts text, so nothing that reads a word's effect from its record can describe it. After `42 constant ANSWER`, `create BUF 8 allot`, `variable V` or `PTR-VARIABLE P` the record's facts offset (bytes 32-39) is 0, where `: CW ( n -- n ) 1+ ;` has `( n -- n )` and a word made by a source does> definer has its clause's effect. Such a word takes its definer's text only if that text is already interned (src/core/checker.f FIND-FACTS! :15422), because a created body is open at `here` and no text can be laid there. habu-describe-a-published-501824c2 needs these texts. Acceptance: settle which cell carries the created effect from the top-level step to the publication; each of the four words then has the text of its effect, read back through CHECK:FACTS@. Tests also show that a failed REPL line which amended an older word's facts gives that record its former text, that a text a failed `evaluate` dropped is never read as a live record's, that the casts READ-PACK, MUT-PACK and OWNER-VIEW-PACK (src/lib/c2-memory.f:337, :338, :437) read back from their texts unchanged, and that amending a sealed word is rejected by name. Depends: none. Claim: unassigned.
