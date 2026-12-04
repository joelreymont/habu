---
title: Take no linear value into a generic word that copies it
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T19:22:29.399434+01:00"
---

Problem: a definition whose generic var is copied, dropped or moved through memory and still generic at its end publishes the var without NLINEAR, and LIN-EFF-PASS only compares in/out counts, so a caller binds it linear: /tmp/carl-o2/prb.f (: D2 ( c c -- c c ) drop dup ; called on two prbtok) loads and prints 1 1, erasing one token twice and leaking the other; /tmp/carl-o2/mem.f (tuck ! dup @ swap, bare and in a quotation) loads. The same holds for an implementation installed with `is` or stored in a typed quotation cell (`[: drop dup ;] is DD` with `defer DD ( c c -- c c )`). Acceptance: both files are rejected at the caller's call, and the deferred form at its `is`, with a diagnostic naming the word and what it does with the value (copies, drops, binds to a local or moves through memory); non-linear callers of such words still load; a test holds each. Depends: none. Claim: unassigned.
