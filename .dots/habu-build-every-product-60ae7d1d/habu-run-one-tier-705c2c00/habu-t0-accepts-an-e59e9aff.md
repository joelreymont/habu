---
title: T0 accepts an uneven if/else join
status: closed
priority: 2
issue-type: task
created-at: "2026-10-30T10:56:42.340133+02:00"
closed-at: "2026-12-08T10:02:41.492993+01:00"
close-reason: no one shown to meet it
---

Problem: T0 compiles an `if` whose arms leave different depths when the checker has not judged the body. `TRUSTED: HR ( bool -- n ) if 1 2 else 3 then ; true HR .` prints 2 and leaves a cell behind (E-EVAL-RESIDUE); under `:` the checker rejects it at `then`. RECONCILE (src/habu/t0.f:1327) joins the arms without comparing depths. Comparing its counts of stack entries would be wrong: a call spills every entry to memory, so two arms of equal depth can arrive with different counts. A sound check needs the real depth, entries in registers plus cells spilled, recorded at SNAPSHOT (:1250) and compared at RECONCILE. Besides `TRUSTED:` bodies, which habu-delete-the-trusted-42b30edd removes, the bodies that may reach T0 unjudged are those of the files src/habu/boot-files.f loads before the checker. Acceptance: T0 rejects an uneven join at its `then` in any body the checker does not judge, with a test seen to fail first, and compiles every even join, a call in one arm only included; or it is shown that no unjudged body can reach T0, and the comment at RECONCILE says why. Depends: none. Claim: unassigned.
