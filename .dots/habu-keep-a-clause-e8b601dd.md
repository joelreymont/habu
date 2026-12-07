---
title: "Keep a clause's facts on the made word"
status: open
priority: 2
issue-type: task
created-at: "2026-11-25T19:34:25.776025+01:00"
---

Problem: a word that a definer makes drops the facts of its `does>` clause. With `TYPED-VARIABLE KV [ -- ]`:

    : DF ( -- ) create does> ( -- ) drop parse-name drop ;
    DF W1
    : USE ( -- ) [: W1 ;] KV ! ;

loads, and running KV's quotation swallows the next source token. `[: parse-name drop ;] KV !` is E-MISMATCH.

Cause: `CHECKER-RECORD-CREATED` (src/core/checker.f:20233) gives the made word the clause's rows only, and `TRUST-RAW` (:25083) clears the facts a body would have given the record.

Acceptance: the load and tools/check.f reject USE as they reject the same quotation with the clause's text in place of W1; a diag-position case holds it.

Depends: none. Claim: unassigned. A proposal: .out/designs/made-word-facts.md (root checkout); its line numbers are out of step with the source.
