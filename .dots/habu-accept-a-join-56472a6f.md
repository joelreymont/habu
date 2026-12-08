---
title: Accept a join of literals one of which returns its input
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T08:32:07.580100+01:00"
---

Problem: with TYPED-VARIABLE KV [ -- ], `: S ( bool -- ) [: ;] swap if [: dup KV ! ;] else [: KV ! [: parse-name drop ;] ;] then execute drop ;` is rejected at `then`, though both arms store only the `[ -- ]` they are given and the parsing quotation is dropped. The join copies the first literal's type `[ a -- a ]` with one term for its input and output, so the second arm's output facts (`parses`) widen the input too. Copying the input apart from the output is unsound: `[: dup drop ;]` joined with `[: drop [: ;] ;]` and run on a parsing quotation must still hand back a parsing one. The joined type needs its output to be the input joined with the other side's output, not one widened term. Acceptance: S loads; the `[: dup drop ;]` program (test/xt-effect-test.f, "a join keeps a literal's input its output") stays rejected; both are xt-effect cases. Depends: b50b9930 and f8c5b3f3 land. Claim: unassigned.
