---
title: Write the profiler once in Habu
status: closed
priority: 2
issue-type: task
created-at: "2026-10-25T22:57:08.851766+02:00"
closed-at: "2026-11-29T13:44:05.760870+01:00"
---

Goal (Joel 2026-11-29, approved): one profiler in typed Habu, sampler included, for arm64 and x86-64. Today it is two hand-written twins (src/habu/prof.f with arm64 encoder rows, src/habu/prof-x64.f loaded by src/habu/kernel-x64.f), and x86-64 does less than arm64: it counts one sample per signal, scans at most PROF-WALK-CELLS, leaves samples in C uncharged, counts ticks on any thread, has no control lock or admission handshake, and a profiled Tender load records 791 samples for 11.2 s armed (docs/debugging.md:296-301 lists the x86 exceptions).

Design:
- src/habu/profiler.f is typed Habu baked into the engine and compiled by each machine's T0, its sampler SAMPLE ( pc sp link region dbase -- limit:bool ) included.
- Per machine, by hand, only: a SIGALRM entry (carve a data stack on the signal stack, read the five saved registers, zero the region register, call SAMPLE through its cell, and on true restore the region and call LIMIT); five private primitives (thread-self, thread-handle, thread-signal, thread-release, sample-signal); one cell call in each of the two rewind helpers; on x86-64 a context-free monotonic-ns read.
- Three PROVIDED-XT cells: SAMPLE-CELL, LIMIT-CELL (LIMIT-EXIT), REWIND-CELL (REWIND ( cp ndict -- )).
- The nine prof-* words keep their names and behaviour; spec/ProfClock.tla models the same machine.
- REWIND returns at once when nothing in the reclaimed range is deferred or indexed: today every cp!/ndict! lowering runs a whole-profile sync (prof.f LPROFRECLAIM, prof-x64.f RECLAIM,), about 0.76 ms each, which makes a profiled library load about five times slower.

Order: the children, each after the ones it names. If the arm64 measurement shows the Habu sampler too slow or too large, stop after the control side.

Acceptance: prof-x64.f and the arm64 assembler handler are gone and prof-abi.f keeps only the facts the kernel builds the SIGALRM entry and the timer with; test/gate-debug-lib.f's GDB-PROFILER* cases, test/prof-index.f and test/prof-rewind.f pass on both machines; a profiled Tender load's sample total equals its armed ms and its wall time is within a tenth of the unprofiled load's; hb's size and the sampler's cost are compared with master's; a warm build equals a cold one.
