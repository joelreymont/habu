---
title: Judge a kept callback at the final type
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T01:31:20.132080+01:00"
---

Problem: a call judges a quotation argument's input against its variable before a later argument widens that variable. With `TYPED-VARIABLE KV [ -- ]`, `TYPED-VARIABLE FL bool` and `: F ( a [ a -- ] a -- ) {: x f y :} FL @ if x else y then f execute ;`, `: T ( -- ) [: parse-name drop ;] [: KV ! ;] [: ;] F ;` loads, and KV can hold a quotation that parses. Acceptance: T is rejected at F whatever the order of the arguments; a test/xt-effect-test.f case holds it. Depends: habu-pair-a-generic-472117dd. Claim: unassigned.
