---
title: Mint the length and count roles only from checked cells
status: open
priority: 2
issue-type: task
created-at: "2026-11-17T17:04:25.006761+01:00"
---

Problem: the global casts `>IDX`, `>LEN`, `>COUNT` and `>OFF` (src/core/roles.f:102-112) mint a role from any cell, `STR-LEN`, `STR-OFF` and `STR-COUNT` (src/lib/string-option.f:109-116) wrap them, and `>str` (src/habu/prims.f:462) makes a string of any length, so a negative cell becomes a length. With `require src/lib/string.f`:

- `: A ( -- ) SB-RESET s" abc" SB-APPEND s" x" STR:DATA -2 >str SB-APPEND SB$ STR:LEN . ;  A` prints 1: the builder moved back over its text.
- `create BB 16 allot  TYPED-VARIABLE BL len  : A ( -- ) BL BUF-RESET s" x" STR:DATA -3 >str BB 16 BL BUF-APPEND BL BUF-LEN@ . ;  A` prints -3: the buffer's length cell holds it. `BUF-CHECK-LEN` (src/lib/string-option.f:140) tests only the upper bound.

NUM's roles (src/lib/num-types.f) are minted only by a validator, or by a cast in a package that has shown the value is the role.

Acceptance: no global cast mints a count, length, offset or index role from an unchecked cell. A string's length is checked where a `str` is made, so both programs are rejected by the checker or throw E-STR-BOUNDS before they store. One role per meaning across src/lib/string.f and NUM. A role's least value is a NEWTYPE clause, `NEWTYPE len LEAST 0`.

Depends: 9f752b95. Claim: unassigned.
