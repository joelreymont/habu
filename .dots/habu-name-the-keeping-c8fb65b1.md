---
title: "Name the keeping type's hand in every may-run note"
status: open
priority: 2
issue-type: task
created-at: "2026-12-12T03:14:28.491953+01:00"
---

Problem: a note 'it may run the `X` the type that keeps it hands it' names a type that is not the keeping type's hand. In d7/q00555 of the 9351 checker programs (/tmp/jb-hold/dumps), with `TYPED-VARIABLE QF-X0P [ [ -- ] -- parses ]`, `TYPED-VARIABLE QF-XBP [ [ -- renders parses ] -- parses ]`, `TYPED-VARIABLE QF-YR0R [ [ [ -- renders ] -- ] -- renders ]`, `: QF-H1 ;` and `: QF-H2 5 {: x:n :} dup QF-YR0R ! >r QF-XBP @ r> execute QF-H1 ;`, master rejects `: QF-Z ( -- ) [: dup QF-X0P ! [: ;] swap execute ;] QF-H2 ;` with expected: `[ [ [ -- renders ] -- parses ] -- renders ]` and a note naming `[ [ -- ] -- parses ]`, where the hand is `[ [ -- renders ] -- parses ]`. The same holds in d7/q01129 (names `[ [ -- ] -- renders parses ]`, hand `[ [ -- renders ] -- renders parses ]`), d7/q01769 (line 33, names `[ -- parses ]`), d11/q00962 (names `[ [ -- ] -- parses ]`, hand `[ [ -- renders ] -- parses ]`), d11/q02139 (names `[ [ -- ] -- renders parses ]`, hand `[ [ -- parses ] -- renders parses ]`), d11/q02687 and d11/q02731 (name `[ [ -- ] -- parses ]`, hand `[ [ -- parses ] -- parses ]`). Acceptance: every may-run note names the keeping type's hand word for word (or is dropped where no hand applies); a test in test/diag-position-test.f; every verdict unchanged on the 9351 programs. Depends: none.
