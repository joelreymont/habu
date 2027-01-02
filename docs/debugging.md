# Debugging the self-hosted standalone

Tools and procedures for diagnosing native engine failures, from a load
rejection to a profile.

When checked code misbehaves, reduce the failure, find which layer is wrong
(declaration, checker, compiler or runtime) and fix that layer.

## Where a load rejection happened — read the message

A rejection the engine raises while reading source names the file, the line
and the column of its token. The file is the resolved, canonical path of the
**innermost open** file, so a nested `require` names the file that actually
holds the offending token, not the entry the command line asked for. The line
counts newlines from the start of the file.

A rejection with no include frame open names no place, because there is no
file to name: the root source stream's own text (src/habu/main.f `ROUTED`:
stdin when `hb` has no argument, tty or piped, or the `--load` stream itself)
and the engine's own boot prefix. The program file of a plain `hb <file>` is
an open file and is named. A string `evaluate`d *inside* a
file is placed at its own token while it is a slice of the file's own bytes
(`parse-name X evaluate`); any other evaluated string's rejection is placed at
the word in the file that ran it, with a note quoting the evaluated line and
marking the cause.

An undefined word (`E-UNDEFINED`), an interpret-level rejection
(`E-LAYOUT-VALUE` and its siblings) and the checker's rejection in a body are
placed at their token the same way. A loaded file that leaves cells is
rejected `E-EVAL-RESIDUE` once, at the innermost file. A tool's label replaces
the path of the file it labels. For a rejection that names no place, search
the source for the named definition, or bisect.

## Reading an exit status

An uncaught throw runs the process-exit hook and then exits by its code. A
code from 1 to 255 is the exit status and prints nothing: `42 throw` exits 42.
In a source the engine runs (a file, `--load`, stdin, a `require`d file, a REPL
line) any other code prints one record and exits 85: `error[NAME]`, NAME being
the code's name in `src/lib/error.f` (`E-THROW` for a code with none), with a
`reason` note when that throw, or the one it throws on, stated a text with
`REASON:THROW`, a `code` note, at the word that threw it in the innermost text
it left. A `thrown by` note names the loaded word whose `throw` began the throw,
and its file, and a `called by` note each loaded word on the call chain above
it, innermost first, up to the text's word. Past 64 calls, hb's own counted,
only the innermost 32 and the outermost 32 are kept, with one `called by` item
`(N calls left out)` between. A word whose call compiles as a tail call, one
nothing follows on its path, is gone from the stack while its callee runs, so
it is absent (as in "Sampling profiler"), as is a copied word holding a call,
whose mention compiles its call into the caller; a word hb carries, the
thrower included, is not named; a quotation is named by the word it is written
in. For the same reason a stripped build's
`E-CANNOT-RUN-STRIPPED` can name, as the caller of a run word, a word whose
source never mentions it: a copied word it mentions flattened the call into it.
A program that catches the code and throws it again moves the record to its
own throw, unless the code carried its record and the program throws it on in
the body that caught it (docs/forth.md "A caught code thrown in its own body
throws on"), when the chain goes on through the catching word. A stripped
application prints the same record with no place and exits 85. A throw of a
computed 0 (a literal `0 throw` is
rejected) throws
`E-THROW-ZERO`, which a `catch` answers; uncaught, it stops its text with that
record, placed at the word that threw it; out of a program's MAIN that record
has no place. Both exit 85. A rejection prints its record and exits 70; a build
whose code goes on after a rejection it sent, caught or kept without a throw,
exits 85 and adds nothing to the records sent. A one-byte diagnostic and a clean
exit means a raw engine capacity path, not a throw.

## Failing the system's memory maps

`strace -f -qq -o /dev/null -e trace=mmap -e inject=mmap:error=ENOMEM:when=K bin/hb ...`
fails the K-th mmap of each process the run starts: strace counts per
process, so a spawned verifier or build child has its K-th fail too. hb is
dynamically linked, and up to K = 7 the failure lands in glibc's loader before
hb's code runs: it crashes with SIGSEGV or fails to map libc and exits 127.
Past those the failure is hb's, which exits 71 and names the bytes and what
they were for. The same run with no inject and `-o FILE` counts the maps, the
range of K to sweep.

## `.s` and `.` — stack inspection

`.s` prints the whole data stack (base..top), one signed decimal per line,
**non-destructively**. Interleave it to "step" through a word and watch the
stack:

```
: GO 11 22 33 .s + + . ;   \ .s prints 11/22/33, then GO continues -> 66
```

For build-time underflow, also probe with `depth .`: `.s` walks the saved
base-to-top range and can hide a negative depth after a native emitter corrupts
the build stack. `.` pops and prints one value, for a specific intermediate.

A probe in `src/habu/linker.f` shows only in a rebuilt engine:
`tools/hb-build.f` runs the linker inside `bin/hb`, not the source file.

## The debugger: watched cells, `step`, breakpoints

The engine bakes the debugger as package DEBUG (`src/habu/debug.f` lists its
commands). `using DEBUG`, once in a session or at the head of a program, opens
its commands for bare use; a one-off call qualifies the name instead, as in
`' WORD DEBUG:BP+`. Every example below assumes `using DEBUG` ran.

**Watched cells.** `BPW+` adds a cell address, `BPW-` removes it, `BPW-CLEAR`
clears all, `BPW.` lists `address value` pairs. Both `step` and breakpoints
print the watch table.

**`step`** (in the REPL, `bin/hb` on a tty): `step 5 dup * 3 +` runs the rest
of the line one token at a time, echoing each token and printing the data stack
and watch table after it executes.

**Breakpoints on compiled words.** `' WORD BP+` is one-shot, `' WORD BP*`
fires on every call, and `N ' WORD BPN` fires on every call after the first N
(the supported conditional breakpoint). `BP-` removes, `BP.` lists.
A copy word's mention compiles its steps into the caller, so a breakpoint on one
fires only for a call through its xt or from top level; `BP+` says so.
Neither profiler names a mentioned copy word either: the sampling profiler
charges its ticks, and the memory profiler its takes, to the word it was
copied into. A word marked `keep-call` (`: LEAF ( n -- n ) 1+ ; keep-call`) is
always called, so a breakpoint on it fires at every mention and both profilers
find it on the call chain.
`src/habu/debug.f` says what a hit prints. Feed its `habu-bp-lr:` value to
`tools/code-owner.f` (below) to name the word the body returns into, usually
its caller: in a seeded engine that pair is the only way to answer "who called
this?", because lldb cannot plant a breakpoint in the compiled code region at
all.
Each word takes the target as an xt, which must be an instruction-aligned entry
in the live compiled code region; engine-text primitives are rejected.

**Direct-call continuation breakpoints (Linux AArch64 and x86-64).** In a single-threaded
debug session, `offset ' CALLER ' CALLEE BP-CONT+` arms one hit at the
instruction after the direct call and returns its PC. The offset is the
call instruction's byte offset from the caller's execution token; obtain it
from `code-dump`. The actual instruction must call the named callee (its
execution token or direct body). Inlined calls, tail calls, indirect calls through execution tokens, and
conflicting breakpoints are rejected. The breakpoint is set from the named
caller’s instruction, never inferred from a callee entry’s LR. On x86-64,
the decoder walks the caller to the instruction boundary before interpreting
a signed rel32; an opcode byte inside an operand is not a call. The first execution of that
continuation consumes the observation; a recursive call through the same site
can consume it before the outer frame. A branch that joins at the same PC
also triggers the breakpoint, even if the call was not taken. The debugger
does not claim dynamic return ancestry. Cancel an unhit observation with
`PC BP-CONT-`, for example after a throw bypasses the continuation.

Match the returned PC against the first value in a `habu-bp:` record.
Continuation hits add `habu-bp-cont:` before the usual data-stack dump: Linux
thread ID and interrupted native SP as fixed-width hex lines. On AArch64 the
record continues with x9 through x15, then d16 through d22. These are raw
registers, not typed results: result cell i, counted from the deepest of those
the callee gives back in registers, is in x(9+i), or in d(16+i) when the callee
types it `r`; interpret only those. On x86-64 the result is in the following Habu data-stack dump,
and no link-register line is emitted for the continuation. This observes a live
Habu test image, not the correctness of a separately built stripped binary.

**External breakpoints.** For a word with a register body, its `bin/hb.map`
address is the stack-ABI entry: a wrapper whose first `bl` calls the body,
which compiled callers call directly. A gdb or perf breakpoint at the map
address sees only calls through the xt (`execute`, deferred words); break at
that `bl`'s target to count every call. Count with `perf stat`, never by
counting `perf record -c 1` samples: record writes some hits twice (one
sample repeated with the same timestamp, instruction count and counter
value) and drops others, so R-RES read 26,276,985 from records where all 31
`perf stat` runs counted 26,273,753.

`cp@` is stable only inside a compiled word: the interpreter compiles each
top-level line into a transient buffer at `cp@`, so a top-level `cp@ patch32`
clobbers the executing line (SIGILL). Write a runtime stub at `cp@` from inside
`: WORD … ;`. To verify emitted primitive bytes without running them, compute
the exact ARM64 encodings and search the on-disk `bin/hb` for the contiguous
stream — ASLR slides the xt, file bytes do not move.

## gdb/lldb — native stepping boundary

Use the Habu stepper, breakpoints, watch cells, and `code-dump` first.
Use gdb on Linux and lldb on macOS only when the fault is in startup or emitted
machine code before the Forth debugger is reachable. Inspect data-stack cells,
DATA header cells, and watch-cell addresses before adding print probes. On macOS,
lldb may need the admin password once. AMFI signature cache keys on the
path/cdhash, so a binary that ran fine can be SIGKILLed at a path that previously
held an invalid signature. Write to a fresh path when in doubt.

A fault the crash handler does not name prints the `habu-crash regs` dump on
fd 2 and then ends by its own signal, delivered again at the faulting pc
(`src/habu/crash.f` C-CRASH-RERAISE, `src/os/linux-x86-64/boot.f` DUMP,): the parent
sees the signal (a shell shows 128 + n, 139 for SIGSEGV), and a core or a
debugger shows the faulting pc, sp and caller frames, not the handler's. A
Linux core holds the code compiled so far and leaves out the rest of the code
region; where C code was running at the fault, or the handler itself faulted,
it leaves out the whole region. A core is written only when RLIMIT_CORE allows
it: `ulimit -c unlimited` before the
run. Linux writes it where `/proc/sys/kernel/core_pattern` says
(`coredumpctl` when that is systemd-coredump). macOS writes it to
`sysctl kern.corefile` (`/cores/core.%P`), and `/cores` is root-owned mode 755,
so a core needs it made writable by an administrator first. Without a core,
run the child under lldb with
`settings set platform.plugin.darwin.ignored-exceptions EXC_BAD_ACCESS` and
`process handle SIGSEGV -s true -p true` before `process launch`; without the
setting lldb catches the Mach exception itself and `continue` discards it, so
the handler never runs. The first stop (`signal SIGSEGV`) is the fault before
the handler runs; after `continue` the handler prints the dump, and the
re-delivered SIGSEGV stops at the same pc and sp, where `bt`, or x30 and the
frame-record chain from x29 (`[x29]` the next record, `[x29+8]` its return
address), shows the callers.

A hung test's core comes from SIGABRT, which a test process neither catches
nor ignores. A run started with `&` from a script inherits SIGINT and SIGQUIT
ignored from the non-interactive shell, and so does every test child it
starts: `grep -E 'Sig(Ign|Cgt)' /proc/PID/status` shows `SigIgn` 0x1006
there (SIGINT, SIGQUIT and the SIGPIPE Habu ignores), against 0x1000 for a
run started in the foreground, so SIGQUIT leaves such a child running. Where
`cat /proc/sys/kernel/yama/ptrace_scope` prints 1, as on spark and neubau,
only an ancestor may trace a process: `gdb -p PID` on a running test
child prints `ptrace: Operation not permitted.`, so take its core instead.

## Forth disassembler (preferred over external disassemblers)

Use the in-process dumps to inspect generated code before falling back to
external tools:

```
bin/hb --load tools/code-dump.f -- ': S ( n -- n ) dup * ;' S
bin/hb --load tools/code-dump.f -- 'require src/lib/affine.f' AFFINE:IDENTITY
bin/hb --load tools/imagedisasm.f -- bin/hb $1000 16
```

A build writes the words it holds to `<program>.map`, one a line under the
`columns` line: `start` counts from the code's first byte, a Linux program's
entry address (`readelf -h`). The words of an engine, and what two differ in:

```
awk '$7 == "word" { print $6, $3, $4 }' bin/hb.map
diff <(awk '$7 == "word" { print $6, $4 }' old-hb.map) <(awk '$7 == "word" { print $6, $4 }' new-hb.map)
```

## Which word owns this address — `tools/code-owner.f`

A debugger stop, a crash dump and a breakpoint all hand back raw addresses in the
compiled code region, where no external symbol table reaches. The dictionary has the
answer:

```sh
<engine> --load tools/code-owner-main.f -- '$181954'
```

The argument is a **region offset**, not an address: ASLR moves the region
on macOS, and `region-off=` is what one run can hand another. Run it inside
the engine under study, the only process where those records exist.

## Dictionary / xref inspection

Semantic dictionary inspection is a live-image Forth surface, not external text
search. `src/habu/xref.f` is baked into `bin/hb`; use `XREF`, `SEE` and
`WORDS` before source search when debugging dictionary ownership.
`XREF NAME` also prints the exact live record's stored checker effect when one
is present; it does not infer an effect from a same-named source definition.

Source navigation uses LOCATE and WHERE, not slices and text searches:
`hb --load tools/locate.f -- NAME`, or `LOCATE NAME` in hb's REPL, prints each
definition of NAME with the comment above it and the lines after it, and
`hb --load tools/where.f -- NAME`, or `WHERE NAME`, its definition lines and
every line of the working tree that uses it, each `PATH:LINE:TEXT`.
`PKG:NAME` finds only that package's word; comments and strings are not
searched.

## External disassembly — last resort

Use external disassemblers only when the native disassembler lacks an encoding.
On Linux, `objdump -d` or `readelf -l` can inspect ELF text and load segments.
On macOS, `otool -tv` can inspect `__text`; verify page hashes against the
embedded CodeDirectory when signature behavior is involved.

## A child-process fixture disagrees with itself — `tools/launch-context.f`

A fixture that spawns a child and asserts its exit code reports a bare number
when it fails (`expected 73 got 70`), which is what makes this class look
environmental: the child printed the reason and the fixture threw it away. Get
the reason before theorising about the launcher.

- Wire every child-rc assertion in a fixture through a helper that calls
  `SPAWN-REPORT:CHILD` (`src/lib/test/spawn-report.f`) on a mismatch: it prints
  the wanted and got rc, the captured stdout/stderr and the launch context.
- `bin/hb --load tools/launch-context.f` prints only the context, so the same
  report can be taken under different launchers and diffed. Every line starts
  `ctx `; a stale `PWD` shows up as a yes/no split between cwd and `PWD`.

```sh
bin/hb --load tools/launch-context.f | grep '^ctx ' | sort > /tmp/pipe.txt
script -q /tmp/tty.log bin/hb --load tools/launch-context.f >/dev/null
grep '^ctx ' /tmp/tty.log | sort > /tmp/tty.txt
diff /tmp/pipe.txt /tmp/tty.txt
```

Before concluding "environment", check the cheaper explanations: the test may
not be registered in `test/gate-stdlib-cases.f`, and a fixture that asserts a
specific exit code may simply be asserting a code the tree stopped producing.

## Stack diagnostics — which one you are looking at

A kernel exit line that ends in `lr <lr>` reads
`<class> habu: <text>[ <value>] lr <lr>`, the value and `<lr>` each `0x` and
16 hex digits. `<lr>` is the return address the rejecting primitive or guard was
called with, or the interrupted code's link register when a signal handler
exits.

Every VM stack is a guarded mapping and compiled code carries no bounds check,
so the message names the mechanism that caught the fault
(`src/habu/stack-abi.f` and `src/habu/crash.f` hold the rules):

- `E-INPUT-UNDERFLOW` (exit 70) at the token: the checker rejected a
  top-level call whose word's effect takes more cells than the stack holds,
  before the word ran.
- `E-UNDERFLOW` (exit 85) from the kernel: compiled code reached through
  `execute`, `catch`, `finally` or a quotation read below the data stack's
  base. The kernel throws it, so a `catch` receives it; uncaught, its record
  stands at the word that ran. The REPL recovers the line.
- `E-UNDERFLOW` (exit 70) at the token: a word ran and left the stack below
  its base because its body consumes more than its record states: a word
  defined with checking off, or a `TRUSTED:` body that drops more than it
  declares.
- `error[E-STACK-BOUNDS]: the data|return|loop stack ran past its bounds`
  (exit 102): an overflow, or a below-base access where no underdepth throw
  applies (a task's own stack, a stripped AOT image). The record is written
  and the code thrown: a `catch` receives 102, `EXIT-STATUS:STACK-BOUNDS`,
  and a task ends with it; with no catch frame, or in a callback before its
  dispatch's catch, the process exits 102. The note `in` names the word
  whose code ran; `at` gives the address instead when no dictionary record
  holds it or the image is stripped.
  Match the prefix `error[E-STACK-BOUNDS]` unless the stack matters.
- `error[E-STACK-BOUNDS]: the machine stack ran past its bounds` (exit 102):
  the OS thread's own stack overflowed, typically unbounded recursion. Where
  a Habu word overflowed it with a catch frame on the thread, the record is
  written and a `catch` receives 102, `EXIT-STATUS:STACK-BOUNDS`, except on
  Windows and in a callback before its dispatch's catch, which hides its
  caller's; otherwise the process exits 102. Its note is `in`, the word at the
  pc, where a Habu word overflowed it, and `at`, the interrupted pc, where
  other code did or no dictionary record holds the pc.
- `error[E-MEMORY-FAULT]: a read or write faulted`, or for a jump `a jump to
  an address holding no code` (exit 110), notes `address` and `in`: Habu code
  read, wrote or jumped to unmapped, unwritable or not executable memory, or
  jumped to a zero word of the code region. It
  is thrown on the faulting thread, so `catch` receives 110 and a task ends
  with it; the record is written even when a catch takes the throw.
- These records have REJECTION's form, prose or JSON.
- `habu-crash regs [...]` and one hex value per line: any other fault: a
  SIGSEGV or SIGBUS in C code or a signal handler, a jump made inside a
  foreign call, a second fault while one is delivered, and
  SIGILL other than at such a zero word, SIGTRAP and SIGFPE. After the dump the process dies by that signal
  at the faulting pc, with a core when RLIMIT_CORE allows (see "gdb/lldb"
  above).

`test/stack-guard.f`, `test/engine-stack-machine.f` and
`test/engine-stack-wide.f` hold worked cases.

## Standalone gotchas a stepper catches fast

- Unchecked native emitters can be visibly balanced but still corrupt the build
  stack through saved-register/frame mistakes; bracket phase calls with
  `depth .`, then factor the offending raw emitter and add a source-shape gate.
- Plain `DO` is do-while (`0 0 DO` runs once); guard zero-trip loops.
- Undefined words must fail closed through the checked load path. If a runtime
  path reaches an unknown word without diagnostics, treat that as a
  checker/compiler RCA before editing downstream code.
- The dictionary search returns the newest definition; use the checker and
  shadow lint when a new word appears to change built-in behavior.

## Sampling profiler

`n prof-on` samples the running program and attributes each tick to the word
whose code holds the interrupted pc, with its callers (`src/habu/profiler.f`,
which a program that calls these words requires, states the surface and the
report format). A word whose call compiles as a tail
call is gone from the stack while its callee runs, so the
callee's samples show `(unknown)` or an outer caller instead of it. The usual
phase measurement:

```
require src/habu/profiler.f
1000 prof-rate  0 prof-on  <work>  prof-off  prof-report
```

- `prof-off` stops the clock and keeps every counter, so the phase just
  measured can be reported afterwards; `prof-reset` clears the counters for a
  second phase without rebuilding the index.
- `prof-report` prints the top rows twice: by exclusive count, then under
  `by inclusive`. The second section shows a phase word, such as a compiler
  pass, that does no work of its own. `prof-json` prints every attributed word
  and caller edge.
- A sample's callers are the word its return address returns into, then the
  words the frame records name, followed from the interrupted frame pointer
  (x29, rbp), so every caller is a word still running, on both machines.
  A sample taken while a throw moves to its catch is charged to the word
  whose catch frame it resumes, such as `catch`. The walk runs to the top of
  the stack of the thread that ran `prof-on`, a task's included; a sample off
  that stack reads at most `PROF-WALK-CELLS` cells and none past its 4 KiB
  block. Each two words
  the walk names in a row are a caller edge, counted once per sample. The walk
  cannot name code compiled after `prof-on`: a word it called shows
  `(unknown)`, but a sample taken in such code gets its word, that word's
  caller and the caller's caller from the report, on both machines alike.
- A sample inside C (an FFI call, libc's `fsync`) is foreign. On arm64 it is
  charged to the nearest Habu return address, the link register's, else the
  first in the frame records, and its callers are walked from there; the
  header's `foreign charged to callers` says how many. On x86-64, where C
  may use rbp for anything, it names no caller. `foreign` counts only the
  foreign samples charged to no word.
- `n prof-row` prints one word's row whatever its rank.
- Only the thread that ran `prof-on` is sampled, so a task's work shows only
  in a profile that task started. On Linux the profiler's timer signals that
  thread alone; on macOS a tick the kernel delivers to another thread is sent
  on to it.
- A sample counts the sampling intervals elapsed since the last one, so time
  blocked in a syscall (an fsync, a file read) is charged where the sample that
  ends it lands, though the ticks of that wait arrive as one signal.
- A non-zero `prof-on` limit reports from inside the signal handler and exits
  99, or 85 when it cannot write the report, once the sample total reaches or
  passes the limit: the sample that reaches it may count several intervals.
  Words compiled after `prof-on` stay in the `defer` column of that report; a
  program that can reach its own `prof-off` should use one and call
  `prof-report`.

### Profiling the build

`tools/build-profile.f` runs hb's build under `--engine`, or a program's with a
source, for the host or `--target name` under the profiler and writes both
reports to files:

```
bin/hb --load tools/build-profile.f -- --engine /tmp/engine /tmp/build.txt /tmp/build.json
bin/hb --load tools/build-profile.f -- --target wasm app.f /tmp/app.wasm /tmp/app.txt /tmp/app.json
```

Read a row as a ranking only above about 100 samples, and repeat the run to
compare a smaller one.

This is the method for "what does the build spend its time on". `strace -c` and
`perf record` cannot answer it on their own: neither can name a word the engine
compiled for itself, because it is all one anonymous mapping.

### Cross-checking with external perf

`perf record -g` prints every Habu word as `[unknown]`; `tools/perf-map.f`, run
by the hb that was profiled, puts the engine's names back from the `.map` its
build wrote beside it, so copy an hb with its `.map`. The program's own words
stay hex: the map names only the engine's. On arm64 every Habu word that calls
keeps the standard frame record while it calls, so `perf record --call-graph
fp` and a debugger's backtrace follow Habu frames. A sample or stop where a
word holds no frame (before it makes it or after a join ends it), as in a word
that calls nothing, finds the word's return address in x30 only, so the
frame-pointer walk skips its caller.

```
perf record --buildid-mmap -g --user-callchains -e cycles:u bin/hb --load prog.f
perf script -F +pid --show-mmap-events --show-task-events |
  bin/hb --load tools/perf-map.f
```

Frames of any other build stay hex, and a profile that never maps this hb's
build id, records none or is printed another way ends in exit status 66 and a
message saying which.

### Limits

- A profiled program may spawn and capture children; the capture loop restarts
  its `poll` on EINTR against its existing deadline.
- A tick delivered to a thread C started that is not inside a callback runs on
  that thread's own stack.
- When the limit's last sample is foreign the report waits for the next Habu
  sample that weighs an interval, so a program that exits or stays blocked in a foreign call from that
  point on never reports; call `prof-report` yourself.

## Memory profiler

`hb --memory-profile FILE` before `--load` or the program records, on Linux,
the program's memory into FILE, as src/habu/memory-profiler.f's header says;
with `--check`, which it may stand before or after, the check's. A
program killed for memory leaves FILE as it was at its last event. Print it
with the hb that ran the program:

```
bin/hb --memory-profile /tmp/prog.prof --load prog.f
bin/hb --load tools/memory-report.f -- /tmp/prog.prof
```

The tool's header says what it prints and rejects.

## Timing a change

A before-and-after timing runs both sides on one idle host (spark, Linux
arm64), never the shared Mac, with one engine, interleaved in one session for
several rounds each, and compares instructions retired. Separate sessions
drift: zz's run phase moved 40M instructions (0.3%) between two sessions hours
apart with unchanged code, more than many single changes.

spark mixes Cortex-X925 cores (CPUs 5-9 and 15-19) with Cortex-A725 ones,
and an unpinned run lands on either: a SPARQL compile that took 3.79 ms
against master's 3.92 ms, both on CPU 9, timed 6.8 against 3.9 ms unpinned.
Pin both sides to one core with `taskset -c 9`. Where instructions cannot be
counted (`perf stat` needs kernel.perf_event_paranoid below 4) or the host
is loaded, compare TIME:THREAD-CPU-NS (src/lib/time-cpu.f), which leaves
out time preempted. The two core types count on two PMUs, `armv8_pmuv3_1`
for the X925 cores and `armv8_pmuv3_0` for the A725 ones: pin to one type
and name its PMU, or a count covers only part of the run.

An instruction difference under about 300K on the Zen load is layout noise:
the xt memo (`src/core/checker.f` MEMO-SLOT) hashes code addresses, and a
word nothing calls, which moves every later word, moved the load's count by
40K to 285K. Count a smaller change by its own words' exact counts instead.

Cycles compare across fresh copies of each engine, never one copy against
one: byte-identical copies of one engine at one path differ in L1I misses by
which page-cache pages hold the file, 7.12M to 8.62M on neubau's Zen load,
and so in cycles by up to 0.7%, more than many changes; one engine's
instruction count does not move. Time each engine as at least four fresh
copies (`cp` to new names, every engine's in one Habu tree's `bin/`: a copy
outside a Habu tree finds no library sources, and the load is rejected
`E-MISSING-SOURCE`; the tree's path, its length included, enters every path
the load hashes or compares, so engines compared share one tree),
interleaved, check each run's exit status, and count a cycle difference only
where it exceeds the spread between one engine's copies. On spark each run of
a copy falls near one of two L1I TLB states, about 45K or 40M `l1i_tlb_refill`
on the Zen load, or between them; the second costs 75-85M cycles. The bad
state is the engine file cached in 4 KB folios: it sticks to the copy for
later rounds until the file's page cache is evicted, which cures it, and a
copy can turn bad mid-session, so read `l1i_tlb_refill` beside the cycles of
every run and discard a run not in the good state.
Where code lies moves `l1i_cache_refill` on the Zen load by
up to 4.6% with no code changed (a dead word that shifts every later word): a
cycle difference between two engines counts only when it holds across several
layouts of each, made by inserting a dead word at different places.

A word's cost per call comes from exact counts (a counter build, or
single-stepping it under gdb), never from its sampled share of
`instructions:u` times the total divided by its calls: a sample lands on the
instruction after a load that misses cache, so a word that misses looks
dearer than it is. SYM-FIND-IN sampled as 285 instructions a call and counts
71.8 when stepped; its samples sat just after its bucket load.

Peak memory comes from sampling `/proc/<pid>/status` (VmRSS, RssAnon,
RssFile) during the run: VmHWM, ru_maxrss and `/usr/bin/time -v` miss the
peak, on one CPU or many. Linux raises its high-water mark at an unmap from
per-CPU page counts that lag (mm.h `update_hiwater_rss`, `get_mm_rss`), so
VmHWM falls below an RSS read just before: by up to 44 pages of 16 kB on
neubau pinned to one CPU, in 631 of 1600 unmaps. In 24 of 24 Zen loads
ru_maxrss sat below the sampled peak VmRSS, by up to 764 KB, so one engine
looked 108 KB higher whose sampled peak was 16 KB lower.

The two engines run from trees whose paths have the same length: every path
a load handles grows with its tree's, and the Zen load counts about 0.5M more
instructions per byte. Two byte-identical engines in `jb-t0pool-base` and
`jb-t0pool` differed by 2.38M; built where the names were equally long, by
noise alone.
