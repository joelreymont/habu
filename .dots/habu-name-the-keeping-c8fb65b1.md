---
title: "Name the keeping type's hand in every may-run note"
status: open
priority: 2
issue-type: task
created-at: "2026-12-12T03:14:28.491953+01:00"
---

Problem: a note 'it may run the `X` the type that keeps it hands it' names a type that is not the keeping type's hand: /tmp/jerry-bugs/mayrun/p3.f (master: `[ -- renders parses ]`; K hands `[ [ -- renders ] -- renders ]`), and in the 9351 checker programs (/tmp/jb-hold/dumps) d7/q00555 (names `[ [ -- ] -- parses ]` where the hand is `[ [ -- renders ] -- parses ]`), d7/q01129, d7/q01769, d7/q02929, d11/q00962, d11/q02139, d11/q02687, d11/q02731. Acceptance: every may-run note names the keeping type's hand word for word (or is dropped where no hand applies); a test in test/diag-position-test.f; every verdict unchanged on the 9351 programs. Depends: habu-keep-a-run-7527b078.
