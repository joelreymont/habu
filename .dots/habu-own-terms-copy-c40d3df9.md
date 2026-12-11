---
title: Pair two copies of a nested shared type without walking every path
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T00:13:37.047434+01:00"
---

Problem: a quotation pair where only one side is demanded copies the provided side as an instance (src/core/checker.f HOLD-PUSH, QUOT-PROV-INST), and that copy (QUOT-INST-ROWS, RENEW* in COPY-ONCE mode) reads each quotation it holds through Q>DIN, which opens every unopened own copy; a type that holds another twice at each of n levels is then copied and paired as 2^n distinct terms. `: W ( a -- [ a a -- ] ) drop [: 2drop ;] ;  : TK ( [ a a -- ] -- ) drop ;  : Z ( -- ) [: ;] W W W W W W W W W W W W W W W W TK ;` takes 557 MB (2^8+1 QUOT-INST at 8 levels), and `: TK2 ( a [ a a -- ] -- ) 2drop ;` with `[: ;] W ... W dup W TK2` (16 levels) 1.48 GB. Acceptance: TK's and TK2's check at 16 levels takes under 8 times the CPU time and peak memory it takes at 8; every answer unchanged. Depends: none.
