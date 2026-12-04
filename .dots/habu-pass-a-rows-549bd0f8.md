---
title: "Pass a rows source's constant arguments once"
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T21:35:55.696908+01:00"
---

Problem: src/lib/sparql/store.f ROWS-ITEM$ (:2008) copies a rows call's text, with its literal arguments, into every FROM item; Zen's library id list (737 bytes) is written 67 times in corpus 1627's statement (49 KB, a third of it; about 0.5 ms of parsing). Acceptance: a rows call's constant arguments are written once per statement; answers unchanged. Depends: none. Claim: unassigned.
