---
title: "Judge a kept quotation against what later tokens give it"
status: open
priority: 2
issue-type: task
created-at: "2026-11-18T11:24:58.781881+01:00"
---

Problem: a quotation lands in a slot whose type lacks its facts when the keeping, or the fact, comes from a later token. With `TYPED-VARIABLE KV [ -- ]` each of these loads, and KV can then hold a quotation that parses, which swallows a source token when it runs:

- `: P ( [ -- ] n -- ) 0= IF drop [: parse-name drop ;] 1 recurse ELSE KV ! THEN ;`; with the arms exchanged, so that the store comes first, it is rejected.
- An argument moved to another parameter: `: R ( n [ -- ] [ -- ] -- ) {: a p q :} a 0 > if a 1- [: parse-name drop ;] p RECURSE else q KV ! then ;`
- The same over two calls: `: R ( n [ -- ] [ -- ] -- ) {: a p q :} a 2 = if 1 p p RECURSE else a 3 = if 2 [: parse-name drop ;] [: ;] RECURSE else q KV ! then then ;`
- A join before the call: `: R ( n [ -- ] -- ) {: a q :} a 5 > if [: ;] else q then {: p :} a 0 > if a 1- [: parse-name drop ;] RECURSE else p KV ! then ;`
- RECURSE in a quotation that is then run, in place of the direct call: `[: parse-name drop ;] [: RECURSE ;] execute`
- A loop's back edge: `: USE ( n -- ) [: ;] swap 0 ?do dup KV ! drop [: parse-name drop ;] loop drop ;`
- The same where the loop runs the carried quotation in place of keeping it, so the definition's own facts are too few.
- A `leave` ahead of the back edge: with `TYPED-VARIABLE XV [ n -- ]`, `: L ( n -- ) [: drop ;] swap 0 ?do dup XV ! i 3 = if drop [: create , ;] leave then drop [: create , ;] loop drop ;` loads, though without the `leave` arm the back edge is rejected E-LOOP-CARRIED: the `leave` join writes `creates` into the loop entry's term, so the back edge finds nothing it lacks.
- A join inside the loop body: with `TYPED-VARIABLE FL bool`, `: GT: ( n -- ) [: drop ;] begin FL @ if dup XV ! drop [: create 0 , drop ;] then over 0 > until 2drop ;` loads, as does its twin that runs `[: recurse ;]` in place of the store: the `then` join widens the start quotation in place, so the back edge finds the carried facts already there.
- A join that widens the cell's own type, as a value read from a cell is the cell's pointee term itself: `: G ( -- ) KV dup @ FL @ if drop [: parse-name drop ;] then swap ! ;` with FL a TYPED-VARIABLE of bool; `: H ( -- ) KV {: p :} p @ FL @ if drop [: parse-name drop ;] then drop [: parse-name drop ;] p ! ;`; and with `: SAME2 ( a a -- ) 2drop ;`, `: S ( -- ) KV {: p :} p @ [: parse-name drop ;] SAME2 [: parse-name drop ;] p ! ;`. A generic fetch (`: GET ( ^a -- a ) @ ;`) hands out the same term as `@`.
- A join in an unsigned word: `: EVC ( -- ) s" 1 drop" evaluate-closed ;  : SAME ( a a -- ) 2drop ;  : U dup KV ! [: EVC ;] SAME ;` then `['] EVC U`, which keeps a quotation that renders.
- A parameter returned through a recursive call, `: P ( [ -- ] n -- [ -- ] ) 0= IF EXIT THEN drop [: parse-name drop ;] 0 recurse ;` or `: P ( [ -- ] n -- [ -- ] ) 0= IF drop [: parse-name drop ;] 1 recurse THEN ;`, then `: USE ( -- ) [: ;] 1 P KV ! ;`

Cause: `QUOT-PAIR` (src/core/checker.f:5792) judges a pair once, where it is met, and a join then writes facts into the term in place. Nothing judges the pair again: `RECUR-CHECK` (:14618) meets only kinds and restrictions, `KEEPS-CHECK` (:23982) judges only `is` installs again at a back edge, and `OWNQ-RESTORE` (:18732) covers only the publishing of a signed word. Whether a word keeps its own parameter is known only at `;`, so the facts handed to each own parameter are judged there.

Acceptance: the load and tools/check.f reject each program with E-MISMATCH, whichever arm comes first; a join gives its result the facts of both sides and changes neither side's own type; a diag-position case holds each shape; the xt-effect suite passes.

Depends: none. Claim: unassigned.
