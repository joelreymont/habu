---
title: Design strings as one span
status: open
priority: 2
issue-type: task
created-at: "2026-11-12T08:28:00.839143+02:00"
---

Problem: a `str` is one value, but the program still supplies its length, so a wrong length reads past the storage: `create V 1 ,  create W 65 c, 66 c, 67 c,  : T ( -- ) V byte-view 20 >str type ;  T` prints ABC, the bytes of the next record. `read` takes its destination's length the same way, and readlink, realpath and stat64 write through a destination the caller vouches for (src/habu/prims.f:518-532). Settled: a string is one span of bytes whose length comes from its storage, never from a number the program supplies. To decide: which words may still make a `str` from an address and a length once `>str` is not public (the parser, a C result, a buffer's filled part), how a part of a string is taken, and the order in which Habu's callers (over 4000 lines in about 420 files) and then the consumers move. Until then no read of a string's bytes can be trusted. Acceptance: the design is settled and each step of the cutover is a dot; when they close, the program above is rejected, with a test. Depends: none. Claim: unassigned.
