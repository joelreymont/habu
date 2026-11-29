---
title: "Profiler: a small predicate shows a third of a build's inclusive samples"
status: open
priority: 2
issue-type: task
created-at: "2026-11-10T10:52:28.704734+02:00"
---

Problem: under 'by inclusive' the profiler lists words that were not on the call path. In a warm engine build LINKER:CROSS? (src/habu/linker.f:133, a one-line predicate LOAD calls before LINKED?) shows 4,337 of 13,085 samples, between LINKED? and LOAD. A reader who does not know the code is misled.

Cause, shown by the program below: WALK (src/habu/profiler.f) takes every cell between sp and SCAN-END whose value lies in indexed code for a return address, and a tier-0 frame holds unwritten cells. PROLOGUE (src/habu/t0-arm64.f) saves x30 at entry sp - 16 and then lowers sp by the frame's slots (SP-ADJ, rounded to 16) with a bare sub; a slot is written only when a value is spilled into it. A return address that a returned word's callee saved stays in such a slot. INCL-ONCE counts its word once per sample, and FRAME makes the first hit the sampled word's caller edge. Second path: RET-ENTRY looks up the byte before the cell's value, so a stale cell holding a word's start address is credited to the word laid out just before it, which may never have run.

Measured at 1 ms with the program (bin/hb --load x.f): PW-P shows 0 exclusive and 1044 inclusive of 1044 samples although it returned before PW-R started, and PW-R's 489 samples carry a caller edge from PW-R-W, a word never called. With PW-MAIN-W (the slots written before the loop) PW-P is absent and the edge is PW-MAIN-W's. Disassembly: PW-A2 saves its return address into PW-P at S-32 (S = MAIN's sp); PW-R's sp is S-48 and its slot 2 is S-32, first written after the loop. Not established: that CROSS? in the build gets its samples by the first path rather than the second; which code leaves a word's start address in a slot.

```
: PW-L0 ( n -- n ) 1 + ;
: PW-A1 ( n -- n ) PW-L0 1 + ;
: PW-A2 ( n -- n ) PW-L0 2 + ;
: PW-P ( -- n ) 0 PW-A1 PW-A2 1 + ;
: PW-R ( -- n )
   0 begin PW-L0 dup 300000000 = until
   dup dup dup {: a:n b:n c:n d:n :}
   a b + c + d + ;
: PW-R-W ( -- n )
   0 0 0 0 {: a:n b:n c:n d:n :}
   0 begin PW-L0 dup 300000000 = until
   a + b + c + d + ;
: PW-MAIN ( -- )
   1000 prof-rate  0 prof-on  PW-P drop  PW-R drop  prof-off  prof-report ;
: PW-MAIN-W ( -- )
   1000 prof-rate  0 prof-on  PW-P drop  PW-R-W drop  prof-off  prof-report ;
PW-MAIN
```

More of the same cause: an unwritten alignment pad (the +8 cell of an FPRIM frame, src/habu/habu1.f FPRIM), an xt held in a local (one byte back names the word before it) and a stale [sp] at a prologue count as frames, and a tail call drops its caller. Reproducer (Maki hunt habprof): /tmp/tim-habprof/stale.f run as `hb stale.f` from ~/.local/lib/habu, output stale.out: G2 1609 inclusive of 3218 samples though it ran 17 ms, BEFORE-VICTIM 1600 though it never ran, the variable T0 100%, SPIN's callers G2 and MAIN through tail calls. In Maki this put 60.7 to 68.9 s on STEP-SOURCE:JOB-SLOT, which ran none of it; stale.f's profile must charge each word only the samples taken while it is on the stack and name SPIN's true callers.

The same scan moves exclusive samples: an arm64 sample inside C goes to the first code address found up from sp, stale or not. In an Omabox idle-pass profile (100 us, 19,642 samples, 9,935 of them foreign charged to callers), RECONCILE:CONFLICT-FROM, a binary search over an empty vector, showed 1,700 exclusive samples, about 42 ms a pass, where a thread CPU timer around its 16,222 calls a pass measured under 4 ms.

Fix: the walk steps frame to frame instead of scanning. A tier-0 word that calls keeps its return address at sp + its slot bytes once the prologue has run, so the index must give each word's slot bytes and whether it calls. Not designed: the frames of primitives, tier-1 and kernel code, and a sample taken inside a prologue or epilogue. A filter that skips particular cells is a workaround. The design goes to Joel before a worker starts.

Acceptance: the program shows no row and no caller edge for a word that was not on the call path; the build profile (bin/hb --load tools/build-profile.f -- /tmp/e /tmp/p.txt /tmp/p.json on a warm out root) lists no such word; docs/debugging.md 'Limits' states any case left. Files: src/habu/profiler.f, src/habu/t0-arm64.f (the frame facts the index records), docs/debugging.md. Verify: the program's two runs; the build profile. Depends: none. Ownership: src/habu/profiler.f. Claim: unassigned; the cause hunt is done.
