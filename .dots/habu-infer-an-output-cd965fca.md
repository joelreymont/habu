---
title: "Infer an output quotation's own facts"
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T01:21:10.626687+01:00"
---

Problem: a definition rejected over its declared output prints the declared facts as the inferred ones. With `defer NP ( a -- ^a )`, `: GT: ( n -- ^[ n -- renders parses creates ] ) create , [: recurse drop ;] NP ;` says the quotation does not have `renders` and then `inferred: ... ^[ n -- renders parses creates ]`; with `^[ n -- ]` declared, the inferred line shows no facts though the quotation parses and creates. Acceptance: the inferred effect shows the facts the body's quotation has, the definition's where it recurses; a test/xt-effect-test.f case holds each program. Depends: habu-give-a-quotation-babb45c0. Claim: unassigned.
