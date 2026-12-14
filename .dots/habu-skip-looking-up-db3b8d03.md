---
title: Skip looking up a body token no word can be named
status: open
priority: 2
issue-type: task
created-at: "2026-12-14T13:22:17.122079+01:00"
---

Problem: the interpreter looks up every body token (FIND-SCOPE < DEF-IMMEDIATE, src/habu/interpreter.f near :2141), including tokens no record can hold: of 299,839 lookups on the Zen load, 17,911 are numerals and about 87k are body keywords (if, then, exit, s", OF, ENDOF ...), about 56M instructions (0.27%); BODY-POLICY already reads every body token as a numeral (near :2110) and the checker never looks a numeral up (src/core/checker.f near :27461). Measured exactly on the Zen load (/tmp/lfind-probe). Acceptance: a body token that is a numeral, or a keyword spelling the card forbids any definer to take (docs/forth-card.md:153-156; not one an engine record holds, such as create), is not looked up; every verdict and message unchanged on the 9351 programs; the Zen load falls by about that share; the nine suites pass. Depends: none.
