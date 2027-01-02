\ layout.f - shared native image and dictionary layout constants.
\ A start-up file loaded before require exists, so it requires nothing.

20 constant XREG-RBASE
26 constant DBASE
27 constant NDICT
28 constant CP

\ The general registers the running engine occupies.
\ A compiled routine that writes one of these destroys the engine, except
\ A64-INDEX and X64-INDEX, the loop index, and A64-FRAME, the link of the
\ frame record a calling routine keeps, which each routine restores before it
\ returns.
\ A register claimed here is rejected by every GPR allocation path.
\ Both targets' registers are declared on every target: this file cannot branch
\ at top level and an ARM64 engine emits x86-64 code.
package ENGINE-GPR
public

19 constant A64-DSTACK
25 constant A64-INDEX
29 constant A64-FRAME

\ x21 to x24, A64-HOMES from A64-HOME0, hold no engine state; a throw gives
\ the word that catches back the values they held when its catch began.
21 constant A64-HOME0
4 constant A64-HOMES

\ x9 to x15, A64-PASS from A64-PASS0, carry the top cells a call of a word's
\ body passes, deepest first, and the results it gives back, but for the
\ float cells ENGINE-FPR's registers carry.
9 constant A64-PASS0
7 constant A64-PASS

1 A64-DSTACK lshift
1 A64-INDEX lshift or
1 A64-FRAME lshift or
1 XREG-RBASE lshift or
1 DBASE lshift or
1 NDICT lshift or
1 CP lshift or
constant A64-MASK

\ Each is the twin of the ARM64 register named beside it.
\ DBASE has no register on x86-64: code reads DBASE-CELL in DATA.
3 constant X64-DSTACK          \ rbx, the data stack pointer: A64-DSTACK
12 constant X64-INDEX          \ r12, the innermost loop index: A64-INDEX
13 constant X64-RBASE          \ r13, the user area: XREG-RBASE, x20
5 constant X64-FRAME           \ rbp, kept for the frame record link: A64-FRAME
14 constant X64-NDICT          \ r14, the dictionary record count: NDICT
15 constant X64-CP             \ r15, the code pointer: CP

1 X64-DSTACK lshift
1 X64-RBASE lshift or
1 X64-INDEX lshift or
1 X64-FRAME lshift or
1 X64-NDICT lshift or
1 X64-CP lshift or
constant X64-MASK

;package

\ The float registers a call of a word's body passes cells in: float cell i of
\ the top cells in d16+i, from A64-FPASS0, where an integer one is in x9+i;
\ its results come back the same way.
package ENGINE-FPR
public

16 constant A64-FPASS0

;package

\ The code region's bytes on macOS and Windows; a Linux image's header states
\ its own (src/os/linux/elf.f PT-CODE-REGION).
$2300000 constant REGION
\ The code region's offset past the largest text and its read-write tail: from
\ the image's base on Windows, from __text where macOS hints it.
$2000000 constant REGION-OFF
\ AArch64 BL imm26 reach (+/-128 MiB): direct-BL emission relies on the code
\ region lying within it of __text.
$8000000 constant BL-REACH

\ A dictionary record's bytes. Every record writer stores a nonzero [16], the
\ name's length and flags, and the records grow up through zero pages, so a
\ slot whose [16] is zero was never written or was zeroed by replay-close. A
\ thread's NDICT bounds only the records it knew at its start: a scan for every
\ record's code goes on while its slot lies below main's NDICT-HW-CELL, which
\ every zeroed slot does, or is written, and ends at the first that is neither.
48 constant DREC
\ A name past DNAME-INL bytes or a `;does` clause's (DOES-REC) is out of line:
\ [24] holds its address and [16] DNAME-EXT, which readers test, not the length.
8 constant DNAME-INL
1 constant OWNER-API-PUB-WID
2 constant OWNER-API-PRI-WID
4 constant FIRST-DYNAMIC-WID
\ A `constant` or `create`d word pushes one decided value, and a compiled mention
\ means that value. Only the definer knows this: the value lives in emitted
\ instructions the region rule below forbids reading, and running a word to ask
\ is its side effects. The definer stamps the kind; every reader asks the record.
\ The two-bit kind is an enum: a `constant` pushes a number, a `create`d or
\ `variable` word a DATA address the link rewrites to the image's, so folding
\ the second as the first bakes in the building engine's address. The remaining
\ kind marks an identity retype (a CAST: word, or a MAKE, UNMAKE or NOMINAL-IN/OUT
\ child): its body stays callable, but a compiled mention only renames the
\ checked value.
\ A stamped record's body is the definer's own.
\ Band: bits 50-51 of the record flags cell [16].
package DKIND
public
$0004000000000000 constant VAL       \ kind 1: the body pushes a decided number
$0008000000000000 constant ADDR      \ kind 2: the body pushes its DATA address
VAL ADDR or constant CAST           \ kind 3: a declared identity retype
VAL ADDR or constant MASK
;package
\ DNAME-ALLOC: the aligned DATA allocation start of a created word.
CREATED-BODY-ABI:DNAME-ALLOC constant DNAME-ALLOC
\ DNAME-CELL names the exact one-cell DATA extent made by variable. CREATE
\ leaves it clear: a created body may allot bytewide storage.
$0001000000000000 constant DNAME-CELL
\ DNAME-COPY (bit 49): a copy word, whose encoded steps follow its code.
$0002000000000000 constant DNAME-COPY
\ DNAME-UNITS (bit 52): code of more than one unit, a definition's and its
\ quotations' or clauses', whose unit starts follow it.
$0010000000000000 constant DNAME-UNITS
\ DNAME-BUFFER (bit 46): a DYNAMIC-BUFFER word; its body's first data address is its buffer's head.
$0000400000000000 constant DNAME-BUFFER
\ DNAME-SEALED (bit 45): set on a package's namespace record by seal-package,
\ and on every engine package by its build before program source.
$0000200000000000 constant DNAME-SEALED
\ DNAME-TARGET (bit 44): a target word, which a cross-build does not run.
$0000100000000000 constant DNAME-TARGET
\ [16] bits 44-63: flags above the name length, which every length read clears by this count.
20 constant DNAME-FLAG-BITS
-1 DNAME-FLAG-BITS rshift constant DNAME-LEN-MASK
$1000000000000000 constant DNAME-IMM
$2000000000000000 constant DNAME-EXT
\ DNAME-WIDE (bit 62): the word's recorded effect carries a wider-than-cell
\ value in some row. Such a word runs at top level: the interpret row is typed
\ per cell and carries each multi-cell value as one item of its type, and the
\ checker rejects only an engine stack primitive that would move part of one
\ (src/core/check-walk.f TOP-XPORT-GUARD). Compiled calls inside checked
\ definitions are unaffected.
$4000000000000000 constant DNAME-WIDE
\ DNAME-INT (bit 63): a kernel primitive or engine helper no source may run.
\ Compile-mode references (unchecked code, TRUSTED:
\ bodies) are declared trusted boundaries and unaffected.
$8000000000000000 constant DNAME-INT

\ The profiler's own cells, which open its counter band (BOOT:DICT-BYTES): the
\ sample total and limit, the two buckets, the dictionary base recorded by
\ prof-on, the arena, the clock, the handlers inside and the control words'
\ ticket lock.
80 constant PROF-STATE-BYTES

0 constant DP-CELL
8 constant HND-CELL
16 constant LOCN-CELL
\ The capture's block depth, which scopes the locals it records, and raw state:
\ 0 none, -1 a parsing keyword's operand, d+1 inside a `[type]` span at depth d.
$2DB8 constant CAPDEPTH-CELL
$2DC0 constant TOKDEPTH-CELL
$2DC8 constant RAWNEXT-CELL
$2DD0 constant TOKRAW-CELL
\ SEAL-NDICT-CELL holds the seal-time ndict watermark.
$A8 constant SEAL-NDICT-CELL

$28 constant CUR-CELL
$30 constant WIDN-CELL             \ the next wordlist id the engine hands out
$38 constant HOOK-CELL
$48 constant LOOPSP-CELL
$50 constant TSIG-U-CELL
$58 constant TCSIG-A-CELL
$60 constant TCSIG-U-CELL
$68 constant CRSIG-A-CELL
$70 constant CRSIG-U-CELL
$78 constant PKG-PUB-CELL
$80 constant PKG-PRI-CELL
$88 constant PKG-PARENT-CELL
$90 constant PKG-REC-CELL
\ DEFER-MAGIC: the first cell of the meta trailer `defer` writes just past a
\ deferred word's code, followed by the address of its dispatch cell. A reader
\ holding a record recognises a defer's trailer by this word, never by the
\ shape of what follows the code (an ordinary integer can hold any value).
$4842444546455201 constant DEFER-MAGIC
$1B8 constant BODYLEN-CELL
$1C0 constant RBASE-CELL
$1C8 constant TSIG-A-CELL
STACK-ABI:BASE-CELL constant S0-CELL
$3670 constant ARGC-CELL
$3678 constant ARGV-CELL
$3680 constant ENVP-CELL
\ PROGRAM-FILE-CELL: argv[1]'s string once the launcher runs it as the program
\ file, else 0.
$2DB0 constant PROGRAM-FILE-CELL
\ PEND-CELL: the record of the definition the engine holds open and not yet
\ published, 0 when none.
$3688 constant PEND-CELL
$3690 constant TKA-CELL
$3698 constant TKL-CELL
$36A0 constant INP-CELL
$36A8 constant INE-CELL
\ TOKENS-CELL: tokens the engine has read, a REPL line or evaluated text begun
\ counting as one, a restated token and a comment not. Only differences are read.
$36B0 constant TOKENS-CELL
\ BPTRAMP-CELL: the code address of the persistent-breakpoint trampolines,
\ BREAKPOINT:BYTES of trap instructions reserved in the code band.
$36C0 constant BPTRAMP-CELL
package BREAKPOINT
public
8 constant SLOTS
\ The longest form: a 15-byte instruction and `jmp rel32` on x86-64; on arm64
\ the entry's, two words and a quad, with the 2n + 3 words that move n =
\ ENGINE-GPR:A64-PASS cells onto the data stack around the trap and back.
: TRAMP ( -- n ) HB-TARGET-X86-64? if 20 exit then 84 ;
: BYTES ( -- n ) SLOTS TRAMP * ;
;package
$36D0 constant BPTAB-OFF
$37E8 constant BPWBASE-CELL
$37F0 constant BPWN-CELL
\ EVAL-TOP-CELL: the innermost evaluate frame, zero at rest. EVAL-PREV links
\ each to the frame it nests in.
$43C0 constant EVAL-TOP-CELL
$40 constant EVAL-PREV
$48 constant EVAL-PKG
\ EVAL-INB: the outer evaluate's input-buffer start, which a nested evaluate restores.
$90 constant EVAL-INB
\ EVAL-INP, EVAL-INE: the outer input's read position and end, which the evaluate
\ puts back as it ends.
0 constant EVAL-INP
8 constant EVAL-INE
\ EVAL-TKA, EVAL-TKL: the outer input's last token (TKA-CELL, TKL-CELL), which
\ the evaluate puts back as it ends, so the token never names a buffer released
\ after it.
$A8 constant EVAL-TKA
$E0 constant EVAL-TKL
package EVAL-FRAME
public
\ PEND: PEND-CELL as the buffer began. A definition the buffer opened must
\ close in it, so its end rejects one still open; one already open here belongs
\ to an outer buffer, whose immediate word's evaluate compiles into it, and a
\ throw that unwinds this buffer leaves it compiling.
$A0 constant PEND
\ NDICT: the dictionary count as the buffer began.
$30 constant NDICT
\ CUT: the source owner's cut back to OWNER-MARK, its mark as the buffer began,
\ 0 when no owner declares.
$B0 constant CUT
$F8 constant OWNER-MARK
\ HELD: the checker's held facts count as the buffer began, plus one, 0 when no
\ owner holds facts.
$E8 constant HELD
\ ENCLOSING: the enclosing package's four cells (ENCLOSING below), in its order,
\ which a throw puts back with the open package's.
$B8 constant ENCLOSING
\ PKG-OUTSIDE: PKG-OUTSIDE-CELL as the buffer began, which a throw puts back.
\ A clean exit does too unless a `package` ran; one left open is the includer's.
$D8 constant PKG-OUTSIDE
\ SECTION: SECTION-CELL as the buffer began, which its end puts back.
$98 constant SECTION
\ REQUIRES: the require registry's count as the buffer began.
$F0 constant REQUIRES
;package
EVAL-FRAME:OWNER-MARK CHECKER-OWNER-ABI:OWNER-MARK-SIZE + constant EVAL-FRAME-SIZE

\ PATH-CELL / PATHLEN-CELL: the innermost open include frame's path, 0/0 with
\ no include frame open: the root source stream's own text (stdin, tty or
\ piped, or the `--load` stream) and the boot prefix. The program file of a
\ plain `hb <file>` has a frame of its own. The address is the frame's, not
\ INCLUDE-PATH's, because a nested include overwrites that buffer.
\ INB-CELL: the start of the buffer INP walks. It is not beside INP/INE: $36C8
\ is INDEX-CELL.
\ All three sit in the $2800..$3000 free header band, below $7FF8 for a
\ `DATA <off> LDR` and below DATA-START.
package SRCLOC
private
EXPORT POINTER-STORAGE:RESERVED-PTR-U8-CELL
\ INPUT-END: the byte address after the input the scanner reads.
INE-CELL RESERVED-PTR-U8-CELL INPUT-END
\ CURSOR: the byte address the scanner reads next.
INP-CELL RESERVED-PTR-U8-CELL CURSOR
public
$2800 constant PATH-CELL
$2808 constant PATHLEN-CELL
$2810 constant INB-CELL
\ The loader alone publishes the execution bytes owned by the active file.
\ An inner evaluate changes INB, but never changes this file span.
$2D68 constant OWNED-CELL
$2D70 constant OWNEDLEN-CELL
\ SOURCE-CELL: the address of the process's loader record, its top frame and
\ current root. include.f stores it with `ptr-cell!` as it loads, so a
\ cross-build's copy of include.f routes the store to the image it writes while
\ its code reads the running hb's record.
$2C48 constant SOURCE-CELL
\ The record's first cell is its top frame, the innermost open file's; the next
\ two are the current root's address and length, 0 at the top level. A
\ frame's shared cells: the frame of the file it interrupted, 0 for none, the
\ file's path, its size, -1 until read, its execution copy, 0 when it runs the
\ bytes at FR-BYTES, and FR-BYTES, the bytes' offset from the frame's start.
\ The path sits at FR-PATH, the root right after it, and the bytes at the first
\ cell boundary after the root. No offset depends on PATH-CAP: a cross build's
\ copy of the readers takes the target's PATH-CAP while it reads hb's frames.
0 constant REC-TOP
1 cells constant REC-ROOT
2 cells constant REC-ROOTLEN
0 constant FR-PREV
2 cells constant FR-PATHLEN
4 cells constant FR-SIZE
6 cells constant FR-EXEC-COPY
20 cells constant FR-BYTES
21 cells constant FR-PATH
\ READS-CELL: the process's compile-reads record (src/core/compile-reads.f), as
\ SOURCE-CELL holds its own: a cross-build's copy of that file uses hb's record.
$2C50 constant READS-CELL
7 cells constant READS-PROBE-MAP
8 cells constant READS-PROBE-CAP
9 cells constant READS-PROBE-N
10 cells constant READS-PROBE-XT
11 cells constant READS-PROBE-SUSPENDED
\ ROOTS-CELL: the process's named roots, `hb --root NAME=DIR`
\ (src/core/include.f SOURCE-ROOT:NAMED), as SOURCE-CELL holds its record: an
\ entry a cross-build compiles reads hb's roots as it compiles.
$2C58 constant ROOTS-CELL
;package

$27B0 constant DOESB-CELL
$27B8 constant TRUSTED-CELL
$37D0 constant EVALD-CELL
$3C88 constant TASK-TCB-CELL
\ HALT-UNWIND-CELL: nonzero while a TASK:HALT unwinds the task that observed it;
\ only that task's thread writes it. $3870 is below $7FF8 for `DATA <off> LDR`.
$3870 constant HALT-UNWIND-CELL
$3C90 constant TASKS-LIVE-CELL
\ HIDXP-CELL: the name index, its own mapping: a cell holding the slot count less
\ 1, the count a power of two, then the u32 slots, each 0 or a record index + 1.
$3C98 constant HIDXP-CELL
\ HIDX:CLAIMS: the index's slots that are not 0, live entries plus the stale
\ ones rollback leaves. Engine-emitted code is its only writer.
package HIDX
public
$27C8 constant CLAIMS
;package

\ REGION-ALIAS:DELTA-CELL: the code region's RW alias minus its RX base. The
\ region is mapped twice: code runs from the base and every store into the region
\ goes to its address plus this delta. Each run maps its own alias, so the cell
\ is live state: the boot publishes it and every task region copies it. Below
\ $7FF8 so `DATA <off> LDR` names it directly.
\ Neither view changes protection after boot: compiling never calls mprotect.
package REGION-ALIAS
public
$43B0 constant DELTA-CELL
;package

\ SIGNAL-ABI: the baked async-signal-safe handler stub and the three words it
\ reads. STUB-CELL is the stub's address, a program's sa_handler or console
\ control handler; FD-PTR-CELL is the address of the fd word, through which a
\ program stores its self-pipe's write end. The fd word, STUBBED-CELL (bit
\ sig-1 set while the stub may be sig's disposition) and FLIGHT-CELL (the count
\ of stubs running) are one block a program reaches at FD + 0, 8 and 16. Every
\ boot writes the two published cells and none writes the block: DATA is mapped
\ fresh, so it starts zero.
\ The stub reads the block at the absolute address DATA-VA + FD-CELL, never
\ through x20: a handler runs on whichever thread receives the signal, and that
\ thread's x20 is its own task region.
\ DATA-VA is fixed. A spawned task's region carries neither published cell, so
\ a library reads them once from the main task and keeps them.
\ The cells sit in the $600..$800 hole, below $7FF8 (the boot
\ stores them as `DATA <off> STR`) and below DATA-START.
\ A program reads the two published cells through STUB and FD.
package SIGNAL-ABI
private EXPORT BOOT:data-base
public
$660 constant FD-CELL
FD-CELL 8 + constant STUBBED-CELL
FD-CELL 16 + constant FLIGHT-CELL
$678 constant STUB-CELL
$680 constant FD-PTR-CELL
\ Both answer zero where the boot published nothing.
: STUB ( -- n )
   data-base STUB-CELL + @ ;
\ Read as a pointer: an offset from this task's region would name a different
\ word per task, and a zero one in a spawned task.
: FD ( -- ^n )
   data-base FD-PTR-CELL + 0 ptr-field @ ;
;package


\ GENIO-ABI: the generic I/O layer's per-task cells engine code reads, below
\ $7FF8 (the funnel's first instruction is `DATA <off> LDR`) and DATA-START.
package GENIO-ABI
public
$600 constant OUT-CELL             \ output device's handle, 0 = the built-in terminal
$608 constant IN-CELL              \ input device's handle, 0 = the built-in terminal
$610 constant BUSY-CELL            \ output-funnel re-entrancy guard (0 = idle)
$618 constant ACTIVE-CELL          \ handle of the device an operation runs for (0 = the terminal)
$620 constant WRITE-CELL           \ OUT-CELL's write handler, stored undeclared: no image holds one
WRITE-CELL 8 + constant END
;package


\ UNCGH-CELL: runtime address of the uncaught-throw reporter, written by the
\ link: BTHROW, a leaf, branches through it.
$40C0 constant UNCGH-CELL
\ The callback band: C calling back into checked code.
\ Eight cells every region carries at the same offset. Every cell is correct at
\ zero, which is what a fresh task region, a fresh DATA mapping and a stripped
\ image's DATA all hold.
\   CB-XDS..CB-CP  the VM frame an outbound FFI core publishes after its pops and
\                  restores after its BLR, LIFO
\                  through the core's own $30 stack frame. CB-XDS 0 = no frame.
\   CB-OWNER       the thread pointer of the one thread allowed on this region;
\                  0 = free.
\   CB-FRAME       the live marshal frame of the innermost callback.
\   CB-XTS/BINDINGS growable descriptor and binding tables, read through the
\                  main region at absolute address DATA-VA.
\ A binding holds region, owner and move count. The owner is
\ 0 idle, a thread pointer inside the slot, CB-BINDING-BUSY while a mover holds it,
\ or 4*n + CB-BINDING-CALLER for a binding to the caller's context with n
\ threads inside; such a binding's region is 0.
$41C8 constant CB-XDS
$41D0 constant CB-DBASE
$41D8 constant CB-NDICT
$41E0 constant CB-CP
$41E8 constant CB-OWNER
$41F0 constant CB-FRAME
$41F8 constant CB-XTS
$4200 constant CB-BINDINGS
$4208 constant CB-END
CB-END CB-XDS - constant CB-BAND-BYTES
16 constant CB-POOL                \ boot callback stubs
24 constant CB-BINDING-BYTES
0 constant CB-BINDING-REGION
8 constant CB-BINDING-OWNER
1 constant CB-BINDING-BUSY
2 constant CB-BINDING-CALLER
\ The host's key getter's address and the key, in the main region only.
$4330 constant CB-TLS-GET
$4338 constant CB-TLS-KEY
\ CB-FRAME's marshal frame: C's integer argument registers, then its float ones
\ from here; a result goes in the first slot of either, and C gets both.
$40 constant CB-FRAME-FLOATS
\ The address of C's first stack argument, which every thunk stores.
$80 constant CB-FRAME-STACK
\ HIDX-MIX spreads one name's sequential wids, which a bare XOR packs in a run.
$9E3779B97F4A7C15 constant HIDX-MIX
\ ENGINE-MAIN:XT-CELL is the DATA cell an engine's boot calls its MAIN through.
\ It is a separate cell from APP-ENTRY:XT-CELL because that one also switches
\ the argv and stdin conventions to a saved application's. A fresh DATA mapping
\ reads it zero until set.
package ENGINE-MAIN
public
$3808 constant XT-CELL
;package

\ PROVIDED-XT: cells holding the running engine's words that kernel code
\ calls, stored with `xt!`; x86-64 restores them on every boot.
package PROVIDED-XT
public
$3848 constant EVALUATE-CELL
\ `evaluate-closed` runs its text through the word this cell holds.
$3858 constant EVALUATE-CLOSED-CELL
$3860 constant EVALUATE-RANGE-CELL
\ `policy-admit` and `policy-seal` run these on any thread: a task's DATA holds
\ copies.
$3850 constant POLICY-ADMIT-CELL
$3868 constant POLICY-SEAL-CELL
\ `compile,`, `;` and `literal` run the running engine's interpreter words
\ these cells hold.
$3890 constant COMPILE-CELL
$38B8 constant END-CELL
$3898 constant LITERAL-CELL
\ The profiler's SIGALRM entry calls the sampler SAMPLE-CELL holds and, when
\ it answers true, the report and exit LIMIT-CELL holds.
$38E0 constant SAMPLE-CELL
$38E8 constant LIMIT-CELL
\ Before cp! sets CP or ndict falls, the kernel calls the word this cell holds
\ with ( cp ndict ), the one not moving passed as it is; 0 calls nothing.
$38F0 constant REWIND-CELL
\ On Linux and macOS, after a successful map-anon, mmap, munmap, mremap,
\ calloc, realloc, free or block-note the kernel calls the word this cell
\ holds with ( kind a0 a1 a2 a3 a4 a5 answer ret fp ): the kind below; the
\ call's arguments in order, 0 past the last; its answer: the address,
\ mremap's new one, munmap's 0, free's and block-note's 0; the return address
\ into the calling word; and the calling word's frame record on arm64, its
\ stack pointer on x86-64. calloc succeeds with an answer other than 0,
\ realloc with one or a new size of 0, free and block-note always.
\ block-note's a0 is a block's address and a1 the bytes the calling word
\ holds there, 0 for none: a holder notes 0 before the block's mapping is
\ released. A cell mark that maps or unmaps its table's index or entries
\ calls it likewise as map-anon or munmap, once the table is unlocked. The
\ word's own calls and marks call it again, and a throw from it loses the
\ call's answer, or a mark's store. 0 calls nothing.
$38F8 constant MEMORY-CELL
0 constant MEM-MAP-ANON
1 constant MEM-MMAP
2 constant MEM-MUNMAP
3 constant MEM-MREMAP
4 constant MEM-CALLOC
5 constant MEM-REALLOC
6 constant MEM-FREE
7 constant MEM-BLOCK
;package

\ A child word's shape: from it the engine makes the child's body and the effect
\ it registers. An OFF child adds its parameter, a byte offset, to `^a`,
\ answering `^a` for CELL-OFF, `^^b` for PTR-OFF, `^u8` for BYTE-OFF.
\ A FIELD child's parameter is a committed field id, an INDEX child's a family
\ id, a VALUE child's the number it answers. STORED to ARENA-DISPOSE and
\ DEFERRED are storage children: STORED's parameter is 0, or its type's node
\ when the declaration spells none, BUFFER's, DEFERRED's and DYNAMIC's their
\ element's width in bytes, that of the others their routine's entry, and the
\ effects of STORED, BUFFER, DEFERRED, DYNAMIC, WORK,
\ WORKS, ARENA-NEW and ARENA-DISPOSE answer `^t` for the type t the declaration
\ spells or STORED's node is; HEAP-NEW answers it and HEAP-RELEASE takes it. A
\ USER or USERS child's parameter is its distance in bytes below the end of the
\ calling thread's task-variable area: USER answers `( -- ^t )` there, USERS
\ `( n -- ^t )` element n from there, for the type t the declaration spells. An
\ INIT-GET or INIT-SET child's parameter is the committed field id it reads or
\ writes through its receiver. A MAKE or UNMAKE child's parameter is its
\ product family: MAKE takes the fields and answers the value, UNMAKE the reverse.
\ A NOMINAL-IN or NOMINAL-OUT child's parameter is its DEFTYPE family, or for
\ a payload-free family's TAG that family: NOMINAL-IN takes n and answers the
\ nominal, NOMINAL-OUT the reverse. A SPAN
\ child's parameter is the committed field id of a BUFFER field: it takes
\ `^F<..>` and answers the field's bytes as `SPAN:span<u8>`.

package CHILD-ABI
public
0 constant CELL-OFF
1 constant PTR-OFF
2 constant BYTE-OFF
3 constant FIELD
4 constant INDEX
5 constant VALUE
6 constant STORED
7 constant BUFFER
8 constant BIND
9 constant GROW
10 constant DYNAMIC
11 constant RESERVE
12 constant RELEASE
\ 13 and 14 name no shape.
15 constant WORK
16 constant WORKS
17 constant HEAP-NEW
18 constant HEAP-RELEASE
19 constant ARENA-NEW
20 constant ARENA-DISPOSE
21 constant INIT-GET
22 constant INIT-SET
23 constant MAKE
24 constant UNMAKE
25 constant NOMINAL-IN
26 constant NOMINAL-OUT
27 constant SPAN
28 constant DEFERRED
29 constant VARIANT   \ PARAM a variant id; answers its tag, `( -- fam )`.
30 constant USER
31 constant USERS

;package

\ TYPE-OP's codes on a and b: INT n, PTR a pointer to a, EFFECT an empty effect,
\ IN and OUT b pushed on effect a, NAMED the built-in type or family the a, b
\ bytes spell, READ the one type element they spell.
package TYPE-OP-ABI
public
0 constant INT
2 constant PTR
3 constant EFFECT
4 constant IN
5 constant OUT
6 constant NAMED
7 constant READ
;package

$1D8 constant SSCR-CELL
$1E0 constant GTOD-SCRATCH
$200 constant VSP-CELL
$250 constant VVAL-OFF
32 constant VSMAX


package NCOMP-DISPATCH
public

\ The callback operations are NDEFINITION's, which the COMP-CELL compiler
\ uses. A fresh source
\ compiler may coexist with a retained active compiler in a build window; both
\ operations must follow the active compiler rather than dictionary names.
$3810 constant CALLBACK-STUB-CELL
$3818 constant CALLBACK-ENTRY-CELL
\ BODY-HOOK-CELL, when nonzero, is an xt `( -- ^u8 bool )` the `:` and
\ TRUSTED: heads call with their record pending.
$3838 constant BODY-HOOK-CELL
\ Tier 0's compiler: COMP's COMPILE, installed by COMP:INSTALL through
\ RUNTIME:INSTALL.
$3840 constant COMP-CELL
\ Tier 0's compiler for a body with no text ( val kind ), installed with
\ COMP-CELL; the Habu loop's `constant`, `create` and `defer` call it.
$6C0 constant FIXED-COMP-CELL

\ Latched at the colon (0 no compiler, 1 COMP-CELL); an
\ immediate may only select the NEXT definition.
$388 constant COMP-LATCH-CELL
\ The owner record each cell points at is DATA; its fields are execution tokens
\ of private checker operations.
$360 constant DECL-CELL
$368 constant TARGET-DECL-CELL
CHECKER-OWNER-ABI:RAW-OFF constant DECL-RAW-OFF
CHECKER-OWNER-ABI:EFFECT-OFF constant DECL-EFFECT-OFF
CHECKER-OWNER-ABI:DEFER-OFF constant DECL-DEFER-OFF
CHECKER-OWNER-ABI:CAST-OFF constant DECL-CAST-OFF
CHECKER-OWNER-ABI:LINEAR-OFF constant DECL-LINEAR-OFF
CHECKER-OWNER-ABI:USING-OFF constant DECL-USING-OFF
CHECKER-OWNER-ABI:PACKAGE-OFF constant DECL-PACKAGE-OFF
CHECKER-OWNER-ABI:PUBLIC-OFF constant DECL-PUBLIC-OFF
CHECKER-OWNER-ABI:PRIVATE-OFF constant DECL-PRIVATE-OFF
CHECKER-OWNER-ABI:END-PACKAGE-OFF constant DECL-END-PACKAGE-OFF
CHECKER-OWNER-ABI:EXPORT-OFF constant DECL-EXPORT-OFF
CHECKER-OWNER-ABI:TRUSTED-TICK-OFF constant DECL-TRUSTED-TICK-OFF
CHECKER-OWNER-ABI:PKG-RESYNC-OFF constant DECL-PKG-RESYNC-OFF
\ The rest are called by the engine and the source verifier.
CHECKER-OWNER-ABI:REC-WIDE-PUBLISH-OFF constant DECL-REC-WIDE-PUBLISH-OFF
\ The cut back to the mark a buffer began at, that mark, and the held facts
\ count.
CHECKER-OWNER-ABI:CUT-OFF constant DECL-CUT-OFF
CHECKER-OWNER-ABI:MARK-OFF constant DECL-MARK-OFF
CHECKER-OWNER-ABI:HELD-END-OFF constant DECL-HELD-END-OFF
CHECKER-OWNER-ABI:VERIFY-RECORD-SYM-OFF constant DECL-VERIFY-RECORD-SYM-OFF
CHECKER-OWNER-ABI:VERIFY-FIND-SYM-OFF constant DECL-VERIFY-FIND-SYM-OFF
CHECKER-OWNER-ABI:VERIFY-CREATES-SYM-OFF constant DECL-VERIFY-CREATES-SYM-OFF
CHECKER-OWNER-ABI:VERIFY-RECORD-CREATED-OFF constant DECL-VERIFY-RECORD-CREATED-OFF
CHECKER-OWNER-ABI:VERIFY-SOURCE-DOES-OFF constant DECL-VERIFY-SOURCE-DOES-OFF
CHECKER-OWNER-ABI:VERIFY-RENDERS-OFF constant DECL-VERIFY-RENDERS-OFF
CHECKER-OWNER-ABI:VERIFY-START-OFF constant DECL-VERIFY-START-OFF
CHECKER-OWNER-ABI:VERIFY-DONE-OFF constant DECL-VERIFY-DONE-OFF
CHECKER-OWNER-ABI:VERIFY-TOP-OFF constant DECL-VERIFY-TOP-OFF
CHECKER-OWNER-ABI:VERIFY-DEFERRED-OFF constant DECL-VERIFY-DEFERRED-OFF
CHECKER-OWNER-ABI:VERIFY-REACH-OFF constant DECL-VERIFY-REACH-OFF
CHECKER-OWNER-ABI:VERIFY-SYM-IDENTITY-OFF constant DECL-VERIFY-SYM-IDENTITY-OFF
CHECKER-OWNER-ABI:VERIFY-SYM-SOURCE-OFF constant DECL-VERIFY-SYM-SOURCE-OFF
CHECKER-OWNER-ABI:VERIFY-DEFERRED-BODY-OFF constant DECL-VERIFY-DEFERRED-BODY-OFF
CHECKER-OWNER-ABI:VERIFY-DECL-OFF constant DECL-VERIFY-DECL-OFF
CHECKER-OWNER-ABI:VERIFY-DECL-ARM-OFF constant DECL-VERIFY-DECL-ARM-OFF
CHECKER-OWNER-ABI:VERIFY-CTOR-DECL-OFF constant DECL-VERIFY-CTOR-DECL-OFF
CHECKER-OWNER-ABI:VERIFY-DECL-DISARM-OFF constant DECL-VERIFY-DECL-DISARM-OFF
CHECKER-OWNER-ABI:VERIFY-USES-OFF constant DECL-VERIFY-USES-OFF
\ Completion: the names a top-level cursor sees.
CHECKER-OWNER-ABI:VERIFY-EACH-VISIBLE-OFF constant DECL-VERIFY-EACH-VISIBLE-OFF
CHECKER-OWNER-ABI:WITH-TICK-ORDER-OFF constant DECL-WITH-TICK-ORDER-OFF
CHECKER-OWNER-ABI:VERIFY-SOURCE-CLAUSE-OFF constant DECL-VERIFY-SOURCE-CLAUSE-OFF
;package


\ The open definition's body text lives in one mapped block the engine grows:
\ text at [base, base+cap), then the BODY-SOURCE entries from base+cap, at most
\ cap of them, since every run appends at least its separator and entries at or
\ past BODYLEN drop first. A linked image holds 0 in the four cells, as the
\ engine stores them only in the running hb's header.
package BODY-TEXT
public
$800 constant BASE-CELL     \ the block's address, 0 before the first capture
$808 constant CAP-CELL      \ the text capacity in bytes, 0 before
$810 constant SIZE-CELL     \ the block's length in bytes, 17 * cap, 0 before; guards read BASE and SIZE
$818 constant COUNT-CELL    \ the BODY-SOURCE entry count
8192 constant FIRST-CAP     \ the capacity mapped at the first capture, doubled as it grows
;package

\ A `define-word` definition's items {kind a b off len}, walked where each
\ starts in its text.
package BODY-ITEMS
public
$4340 constant BASE-CELL     \ the block's address
$4348 constant CAP-CELL      \ the capacity in items
$4350 constant COUNT-CELL    \ the items held
private
$4358 constant EFFECT-CELL   \ the effect's schema node, read for the signature
public
$4360 constant LOCALS-CELL   \ the LOCAL items so far: the next one's index
5 constant ITEM-CELLS        \ cells per item
0 constant KIND
1 constant A
2 constant B
3 constant OFF
4 constant LEN
64 constant FIRST-CAP        \ items at the first item, doubled as it grows
;package

\ The kinds of an item. NAME spans the definition's name and SIG its
\ signature with its parentheses; CALL's a is a record index; INT's a is the
\ value; TYPE's a is the schema node of the family `match` or `construct`
\ takes. A KEYWORD or OPERAND item is its spelling alone.
\ LOCAL's a is the local's type node and b its index; LOCAL-REF's a is that index.
package BODY-ITEM-KIND
public
1 constant NAME
2 constant SIG
3 constant CALL
4 constant INT
5 constant KEYWORD
6 constant TYPE
7 constant OPERAND
8 constant LOCAL
9 constant LOCAL-REF
;package

\ The ops of the items a definer appends to its open definition.
package ITEM-ABI
public
0 constant KEYWORD
1 constant OPERAND
2 constant TYPE
\ A call of the word the name binds where the definer runs.
3 constant CALL
\ A call of the word `PKG:TAIL` spells exactly, the top-level package's public
\ one, which no part can shadow.
4 constant CALL-EXACT
\ A local of a type node.
5 constant LOCAL
\ A read of a local's index.
6 constant LOCAL-REF
\ A string literal whose bytes are the spelling, as `s"` gives one; the
\ bytes hold no quote.
7 constant STRING
;package
\ The latest `,` run of a created body.
CREATED-BODY-ABI:COMMA-RUN-CELL constant COMMA-RUN-CELL
CREATED-BODY-ABI:COMMA-END-CELL constant COMMA-END-CELL
CREATED-BODY-ABI:COMMA-BASE-CELL constant COMMA-BASE-CELL
$568 constant RSP-CELL
$570 constant EXITH-CELL
$560 constant LASTC-CELL
$230 constant CREATEP-CELL
$250 constant DEF-TKA-CELL
$258 constant DEF-TKL-CELL
\ CMM-CELL: compile-loop ADT-lowering mode: 0 = off; a `construct`/`MATCH`
\ keyword arms it so the operand tokens are captured before the
\ local/keyword/literal/call/undefined dispatch and never reach lookup. The low
\ $260 hole is not usable: VVAL-OFF ($250) + VSMAX cells spans $250..$350, and
\ DEF-TKA/DEF-TKL live inside it only while the definition NAME token runs, when
\ the virtual stack is empty.
$27A8 constant CMM-CELL
\ COMPILE-PREFLIGHT-CELL: the protected compile-immediate preflight hook. The
\ checker installs it before arming HOOK-CELL; the compiler calls it before
\ every source-defined immediate in a checked body, and 0 is an invalid armed
\ state.
$27E8 constant COMPILE-PREFLIGHT-CELL
\ THROWS-CELL: the number of the newest throw this thread began, zero in a fresh
\ region. A kernel catch throwing a code it took on (habu1.f BRETHROW) keeps it;
\ finally's throw on counts a new one.
$27F8 constant THROWS-CELL
\ PLACE-STAMP-CELL: the number of the throw whose call chain CHAIN-N-CELL and
\ CHAIN-CELL hold, 0 for none.
$2868 constant PLACE-STAMP-CELL
\ CHAIN-N-CELL: the entries of the call chain the throw PLACE-STAMP-CELL numbers
\ has taken, -1 when that throw has no place and so no chain; it may exceed
\ CHAIN-SLOTS. A `throw` that begins a throw sets it to 0, and each switch to a
\ catch (habu1.f EMIT-THROW-SWITCH, kernel-x64.f THROW-SWITCH,) appends the
\ return address of each frame record it unwinds, innermost first.
$2870 constant CHAIN-N-CELL
\ CHAIN-CELL: CHAIN-SLOTS cells. Entry 0 is the place, the return address into
\ the word that called `throw`; entry i is in slot i while i < 32, else in slot
\ 32 + i mod 32, so the innermost 32 entries and the outermost 32 are kept.
$2878 constant CHAIN-CELL
64 constant CHAIN-SLOTS
\ CHAIN-HALF: half the band, a power of two: the walks mask entries by
\ CHAIN-HALF - 1. kernel-x64.f THROW-SWITCH, takes it as imm8 operands, which
\ hold it only up to 64.
CHAIN-SLOTS 2 / constant CHAIN-HALF
\ STAMP-CELL: the number of the throw that carries the kept record, 0 for none.
$2848 constant STAMP-CELL
\ TEXT-STAMP-CELL: the number of the throw that carries the stated text
\ (src/lib/reason.f), 0 for none.
$27F0 constant TEXT-STAMP-CELL
\ TEXT-ORIGIN-CELL: the number of the throw that stated the text, which a throw
\ carrying the text on keeps (REASON:STAMP); read only while TEXT-STAMP-CELL
\ names the newest throw.
$2860 constant TEXT-ORIGIN-CELL
\ EXIT-HOOK-CELL: the process-exit vector, an xt ( -- ) or 0. A deliberate exit clears it and the
\ handler chain (HND-CELL) before the call, so the hook's own die or throw ends the process.
$2818 constant EXIT-HOOK-CELL
\ EXIT-OWNER-CELL: the DATA base of the thread that owns the process exit, 0
\ while none does; below DATA-START so no allot reaches it.
$2840 constant EXIT-OWNER-CELL
\ EXIT-CODE-CELL: the code the process exits with, stored each time the trampoline runs the vector.
$2858 constant EXIT-CODE-CELL
package BOOT
private
CAST: >REGION ( n -- ^u8 )
\ Main's region from any thread; main reads data-base: a cross build's host is not mapped at DATA-VA.
: MAIN-REGION ( -- ^u8 )
   data-base TASK-TCB-CELL + @ 0= if data-base exit then
   DATA-VA >REGION ;
\ The main region's EXIT-HOOK-CELL, the process's one vector.
: EXIT-VECTOR ( -- ^n ) MAIN-REGION EXIT-HOOK-CELL + cell-view ;
;package
\ TOKBODY-CELL .. TOKVSP-CELL, TOKDEPTH-CELL and TOKRAW-CELL: the token-start
\ mark, six cells. Before every token the interpret loop stores BODYLEN-CELL,
\ LOCN-CELL, CAPDEPTH-CELL, RAWNEXT-CELL, CP (as an offset from the region
\ base, like every code position a DATA cell keeps, so no image carries a live
\ address) and the virtual stack's VSP-CELL here. Two other writers: arm64's
\ end or abort of a definition zeroes TOKLOCN-CELL, TOKDEPTH-CELL and
\ TOKRAW-CELL with the locals, and a rejected prefix operand, such as an `is`
\ target, lowers TOKBODY-CELL to its opener, zeroing TOKRAW-CELL when the
\ opener goes too. A throw that unwinds an evaluate frame begun inside an open
\ definition leaves that definition compiling and puts all six back: the text
\ the checker certifies holds no token whose compile the throw abandoned, a
\ `{:` group rejected part way declares none of its names, and the code and the
\ spill a rejected token emitted before its check are gone. A spill
\ only moves virtual stack entries to the data stack and leaves the entries
\ themselves in place, so the depth restores the virtual stack. Every other
\ compile cell is the rejecting word's to leave alone: it checks first.
\ One mark serves every frame. Popping a frame leaves it at the innermost
\ buffer's current token, or at that buffer's end once it exits cleanly, a
\ point after a complete token, so each frame a throw pops keeps its buffer's
\ completed tokens, as the control-flow stack, locals and quotation state do.
$2820 constant TOKBODY-CELL
$2828 constant TOKLOCN-CELL
$2830 constant TOKCP-CELL
$2838 constant TOKVSP-CELL
\ PENDTKA-CELL: TKA-CELL as it stood when an opener stored PEND-CELL, the name
\ token (`:`, kernel:, TRUSTED:) or the word that ran def-open; a source that
\ ends inside the definition is located there. CAST: and defer set PEND-CELL
\ only within their keyword, so no source can end inside them. A transient
\ address like TKA-CELL: no stripped-image claim.
$2850 constant PENDTKA-CELL
\ FLOORREC-CELL: runtime address of the underdepth throw entry, stored at
\ startup because the crash handler that jumps there cannot name an emit-time
\ label: a stripped image bakes the same handler. Zero means no entry, and the
\ fault takes the data stack's bounds case, a throw of 102 where a catch frame
\ exists and the named exit where none does: a stripped image leaves the cell
\ at its mapping's zero, and a task region reads zero because src/lib/task.f
\ copies only the cells it names. It and CODE-END-CELL hold this process's
\ addresses, so boot stores them.
$2CD0 constant FLOORREC-CELL
\ FAULT-MARK-CELL: nonzero from the crash handler's delivery of a memory fault
\ or a stack overflow as a throw until a catch resumes; a fault while it is set
\ dies by the signal, but for a machine-stack overflow, which writes its record
\ and exits 102.
\ A task's region starts it zero: src/lib/task.f copies only the cells it names.
$2D48 constant FAULT-MARK-CELL
\ FAULT-THROW-CELL: the throw the last delivered memory fault or stack overflow
\ began, negated once its text is written, 0 for none.
$2D10 constant FAULT-THROW-CELL
\ FAULT-ADDRESS-CELL: the address that fault read, wrote or jumped to.
$2D18 constant FAULT-ADDRESS-CELL
\ FAULT-AT-CELL: the code address that fault's record names.
$2D20 constant FAULT-AT-CELL
\ FAULT-OWNER-CELL: the dictionary record of the word owning that code, 0 for none.
$2D28 constant FAULT-OWNER-CELL
\ READER-CATCH-CELL: the catch frame a text's reader runs the text in (src/lib/reason.f READER-RUN), 0 for none. A
\ fault no catch inside it takes is the reader's to record, at the token it runs: the crash handler writes no
\ record and zeroes the cell, or in an `hb --check --json` writes none of any fault and leaves the cell.
$2D88 constant READER-CATCH-CELL
\ DBASE-CELL: the first dictionary record's address, every engine thread's
\ DBASE. An engine's boot stores it in the main DATA and src/lib/task.f copies
\ it to a task's region. A stripped program, which has no records, leaves it at
\ its mapping's zero.
$2D90 constant DBASE-CELL
\ REJECTION-JSON-CELL: true when rejections print as JSON. Every thread
\ reads the main DATA's cell; a task region's stays false.
$2D98 constant REJECTION-JSON-CELL
\ REJECTION-OUT-CELL: one more than the descriptor `hb --check --json` writes its lines to, 0 in every other
\ process. While it is set a record that no capture takes is JSON there, whatever REJECTION-JSON-CELL holds.
\ Every thread reads the main DATA's cell; a task region's stays zero.
$2D80 constant REJECTION-OUT-CELL
\ REJECTION-SENT-CELL: the error records the process wrote to a descriptor. Every thread bumps the main
\ DATA's cell, a build's program hb's; a task region's stays zero.
$2DD8 constant REJECTION-SENT-CELL
\ REJECTION-CARRY-A-CELL, REJECTION-CARRY-U-CELL: the bytes of the record STAMP-CELL's throw carries, set by
\ the REJECTION copy that passed it, so a build's hb takes in its program's record before the space closes.
$2DE0 constant REJECTION-CARRY-A-CELL
$2DE8 constant REJECTION-CARRY-U-CELL
\ REJECTION-ENDED-CELL: nonzero once REJECTION:END has begun ending the process on this thread. A region's own:
\ the exit actions run on the thread whose `die` claims the exit, and another thread's `die` blocks.
$2DF0 constant REJECTION-ENDED-CELL
\ MAIN-STACK-TOP-CELL: the main thread's SP once an engine's boot has stored
\ the DATA image; every frame a Habu word makes on that thread lies below it.
\ A stripped program leaves it at its mapping's zero.
$2D30 constant MAIN-STACK-TOP-CELL
\ MAIN-THREAD-CELL: the main thread's pointer, CB-SELF's value, stored by an
\ engine's boot beside MAIN-STACK-TOP-CELL. A stripped program leaves it zero.
$2D38 constant MAIN-THREAD-CELL
\ CLOSED-FREE-CELL heads the idle closed-text data stacks, each idle stack's
\ first cell linking the next. The stacks are this process's mappings, so a
\ process starts with the cell zero.
$2CD8 constant CLOSED-FREE-CELL
\ CODE-END-CELL: the end of the kernel's code, [RBASE-CELL, CODE-END-CELL); a
\ linked program's words follow it. The linker maps the running hb's kernel
\ primitives by it.
$2CE0 constant CODE-END-CELL
\ SHA256-CELL: whether this CPU has the SHA-256 instructions, 0 until asked.
\ Every thread uses the main DATA's cell.
$2CF8 constant SHA256-CELL
\ The probe's answers in SHA256-CELL.
1 constant SHA256-YES
2 constant SHA256-NO
\ PAGE-BYTES-CELL: the process's page bytes, 0 until asked; the main DATA's.
$2D00 constant PAGE-BYTES-CELL
\ DATA-FLOOR-CELL: the lowest DATA offset a rewind of DATA may return DP to, 0
\ for none. Storage published inside whatever is running (a literal segment, a
\ grown callback or task table) raises the floor to its end, so it and every
\ address into it outlive a failed evaluation and a rolled-back generated
\ declaration: each puts DP at the higher of its saved value and the floor. An
\ offset rather than an address, so nothing relocates it: a native or stripped
\ image starts at 0, which no rewind reaches, because every DP it saves is above
\ the `here` it boots with.
$2CE8 constant DATA-FLOOR-CELL
\ PRIM-TABLE-CELL: the kernel's primitive table, count in the cell before, as
\ an offset from RBASE-CELL's address; 0 in a stripped program.
$2CF0 constant PRIM-TABLE-CELL
\ DEF-OCC:PTR-CELL holds the address of the dictionary's occurrence numbers,
\ BOOT:OCC-AT: the last issued, then a u64 for each record. Every engine boot
\ issues them afresh and stores it; a stripped program has none.
package DEF-OCC
public
$2D08 constant PTR-CELL
;package
\ TEXT-SIZE-CELL: the running image's text content size in bytes from the base
\ RBASE-CELL holds - the header's text-size field less IMAGE-TEXT-CONTENT-ADJ.
\ The words that bound the engine's text read it rather than the layout
\ constants they were loaded with: a build window for another OS loads that OS's
\ header offsets. Every boot stores it before a word runs.
$2D50 constant TEXT-SIZE-CELL
\ DPHW-CELL: the release high-water, the highest DP (a DATA offset) that any
\ path lowering DP has lowered it from. Every such path updates it. Space above
\ both HERE and it is still the zero of a fresh page, so `allot` zeroes only the
\ part of its request below it and never touches the pages a large allot
\ reserves. 0 reads as nothing released.
$2D58 constant DPHW-CELL
\ NDICT-HW-CELL: the largest record count NDICT was ever lowered from; the
\ dictionary high-water is the larger of NDICT and this cell. Records are written
\ only at the head, so only a lowering of NDICT leaves published records above
\ the count. 0 reads as nothing retired.
$2D60 constant NDICT-HW-CELL

package NCOMP-DISPATCH
public
$2DA0 constant DOES-SHADOW-CELL
;package
$2DA8 constant TASK-CHAIN-CELL
\ The design seal confines a sealed source to the vocabulary its harness
\ admitted. POLICY-NDICT-CELL is 0 while nothing is sealed, else the NDICT the
\ seal stored; a record at or above that index is the design's own.
\ POLICY-ADMITTED-CELL points at the newest admitted wordlist's node, 0 for
\ none. Every writer of the vocabulary and of the require xt rejects once the
\ seal is set. Only the engine's token reader tests the vocabulary; the native
\ compiler never reads it. An engine's kernel object presets POLICY-NDICT-CELL
\ to 0 and no link writes POLICY-ADMITTED-CELL, so an image starts unsealed with
\ nothing admitted; a root its source set at top level stays, with
\ POLICY-REQUIRE-CELL.
$4898 constant POLICY-NDICT-CELL
$48A0 constant POLICY-ADMITTED-CELL
$48A8 constant POLICY-REQUIRE-CELL  \ ordinary require xt; zero unless opted in
\ CLAUSE-CELL: nonzero once the pending definition has a `;does` clause - set by
\ the `does>` keyword and by does-record, which an imported definer reaches with
\ no keyword - and cleared wherever the engine clears DOESB-CELL. DOESB-CELL
\ stays the clause's offset into the body text, which an imported definer never
\ fills.
$4CA8 constant CLAUSE-CELL
\ Top-row event classes: what a top-level token pushed or is about to run.
1 constant TOP-EV-NUM       \ number literal pushed ( n )
2 constant TOP-EV-STR       \ s" / S\" literal pushed ( str )
3 constant TOP-EV-CSTR      \ c" / C\" counted literal pushed ( ^ )
4 constant TOP-EV-CHAR      \ char literal pushed ( n )
5 constant TOP-EV-TICK      \ ' pushed a found word's xt
6 constant TOP-EV-WORD      \ found word about to execute (pre-BLR)

STACK-ABI:PAGE-BYTES constant PROT-PAGE-MAX   \ the mapping alignment

\ USER-BAND is the per-task header task.f keeps its cells in: TASK-DEFER-OFF,
\ then a cell nothing reads or writes, which keeps the bands after it in place.
\ AREA-CELL holds the end of the calling thread's task-variable area, each
\ variable a fixed distance below it. The link writes main's into every image's
\ header: DATA + DP-CEILING-OFF, on Wasm DATA + RELOC:XTCELL-N-CELL, the top of
\ the header's free gap. NEXT-CELL, main's only, holds 0 or the address of the
\ cell holding the area's bytes, by which the link lowers the image's dictionary
\ ceiling; nothing reads it at run time.
package USER-BAND
public
$5000 constant START
START 2 cells + constant END
$3CB0 constant AREA-CELL
$9CA0 constant NEXT-CELL            \ in the gap past USE-BAND
;package

\ MEM-ABI is src/lib/memory.f's scope head: one cell naming the
\ running task's first scope chunk, 0 until its first scope; that chunk's header
\ names the innermost scope. A region is a fresh zeroed mapping, so every task
\ and every stripped image starts with no scope open.
package MEM-ABI
public
1 cells constant BYTES
USER-BAND:END constant START
START BYTES + constant END
START constant HEAD-OFF
;package

\ FMT-ABI is src/lib/fmt.f's integer render buffer, its three scratch cells,
\ and the base-10^9 limbs for exact binary64 text. src/habu/habu2.f
\ requires fmt.f, so fmt is in the engine's own closure, and a require of
\ src/lib/task.f there would bake the task runtime (pthread, mmap, the FFI
\ staging tables) into the base image. The rule: a module the engine bakes takes
\ a declared band.
\
\ The three cells sit at the band base, a cell boundary, so they are
\ cell-aligned whatever the render buffer's width. The greatest exact
\ coefficient is (2^53-1)*5^1074, 767 decimal digits, and rounding adds at
\ most one, so 86 nine-digit limbs suffice.
package FMT-ABI
public
3 constant SCRATCH-CELLS
86 constant SCI-LIMBS
21 constant NUM-BUF-BYTES
SCRATCH-CELLS SCI-LIMBS + cells NUM-BUF-BYTES + constant MEMBER-BYTES
MEMBER-BYTES 7 + 8 / 8 * constant BYTES
MEM-ABI:END constant START
START BYTES + constant END
START constant NUM-U-OFF
NUM-U-OFF 8 + constant IX-OFF
IX-OFF 8 + constant FR-OFF
FR-OFF 8 + constant SCI-LIMBS-OFF
SCI-LIMBS-OFF SCI-LIMBS cells + constant NUM-BUF-OFF
;package

\ STRING-ABI is src/lib/string-option.f's SB builder, a band because the
\ engine bakes that file: its first room, then the text's distance from that
\ room, the room its block holds past ROOM-BYTES, and the text's length. A
\ build runs the tree's SB code over the running hb's band: an hb whose text
\ fills the first 1024 bytes keeps its room and LEN here, and its text past
\ ROOM-BYTES bytes lies on TEXT and MORE.
package STRING-ABI
1008 constant ROOM-BYTES
public
ROOM-BYTES 3 cells + constant BYTES
FMT-ABI:END constant START
START BYTES + constant END
private
START constant ROOM-OFF
ROOM-OFF ROOM-BYTES + constant TEXT-OFF
TEXT-OFF 8 + constant MORE-OFF
MORE-OFF 8 + constant LEN-OFF
;package

\ FFI-ABI is src/lib/ffi-abi.f's per-task call staging, declared here because
\ ffi-abi.f is baked into the engine.
package FFI-ABI
public
\ The call stubs load x0-x7 and x8, the indirect-result register.
9 cells constant BUF-BYTES
8 cells constant FBUF-BYTES
\ C's limit of arguments in one call (C17 5.2.4.1).
127 constant STACK-CELLS
STACK-CELLS cells constant STACK-BUF-BYTES
$40 constant DLBUF-BYTES
\ The relocation bitmap: bit r for argument register xr, r below RELOC-REGS,
\ then bit RELOC-REGS+c for staging cell c; bit b is bit b mod 64 of cell b/64.
8 constant RELOC-REGS
RELOC-REGS STACK-CELLS + 63 + 64 / cells constant RELOC-BYTES
STRING-ABI:END constant START
START constant BUF-OFF
BUF-OFF BUF-BYTES + constant FBUF-OFF
FBUF-OFF FBUF-BYTES + constant STACK-BUF-OFF
STACK-BUF-OFF STACK-BUF-BYTES + constant DLBUF-OFF
DLBUF-OFF DLBUF-BYTES + constant RELOC-OFF
RELOC-OFF RELOC-BYTES + constant END
END START - constant BYTES
;package

\ FS-ABI is src/lib/fs.f's per-task errno and buffers. 64 text bytes hold
\ every errno's text on macOS (the longest is 47 bytes) and glibc (49).
package FS-ABI
public
256 constant STAT-BYTES
1 constant PROBE-BYTES
64 constant TEXT-BYTES
1 cells STAT-BYTES + PROBE-BYTES + TEXT-BYTES + 2 cells + constant MEMBER-BYTES
MEMBER-BYTES 7 + 8 / 8 * constant BYTES     \ the band base is a cell boundary
FFI-ABI:END constant START
START BYTES + constant END
START constant ERRNO-OFF
ERRNO-OFF 8 + constant STAT-OFF
STAT-OFF STAT-BYTES + constant IOVEC-OFF    \ OS-FILE:PREAD-NOWAIT's struct iovec: base, then length
IOVEC-OFF 2 cells + constant PROBE-OFF
PROBE-OFF PROBE-BYTES + constant TEXT-OFF

\ Fields of the buffer the stat64 and lstat64 primitives fill.
4 constant STAT-MODE-OFF                \ 16 bits
48 constant STAT-MTIME-SEC-OFF
56 constant STAT-MTIME-NS-OFF
64 constant STAT-CTIME-SEC-OFF
72 constant STAT-CTIME-NS-OFF
96 constant STAT-SIZE-OFF
$F000 constant S-IFMT
$8000 constant S-IFREG
$4000 constant S-IFDIR
$A000 constant S-IFLNK
;package

\ REASON-ABI is src/lib/reason.f's per-task cells, a band because reason.f
\ builds for Wasm, where src/lib/task.f does not. The text cells (CODE, TEXT-A,
\ TEXT-U) are written by src/core/rejection.f, by the crash handlers that
\ deliver a memory fault as a throw, by reason.f's builder of that fault's
\ text, and by a `finally` or `c2-invoke`, which holds them in its frame while
\ its cleanup runs and puts them back.
package REASON-ABI
private
\ HOLDS-CELL: the number of this task's `finally` and `c2-invoke` frames that
\ hold their body's throw, with any text it stated, while their cleanup runs; the
\ kernel alone writes it.
$27E0 constant HOLDS-CELL
\ LEVELS-CELL: reason.f's text vector for each hold depth from 1, a
\ nullable<VEC:vector<nullable<VEC:vector<u8>>>>; reason.f alone writes it.
\ Both are fixed cells in slots no build used, so no band moves.
$27D8 constant LEVELS-CELL
public
6 cells constant BYTES
FS-ABI:END constant START
START BYTES + constant END
START constant CODE-OFF
CODE-OFF 8 + constant TEXT-OFF
TEXT-OFF 8 + constant NEXT-OFF
NEXT-OFF 8 + constant HIDE-OFF
HIDE-OFF 8 + constant TEXT-A-OFF
TEXT-A-OFF 8 + constant TEXT-U-OFF
;package

\ OS-TASK-ABI is src/lib/os-task/posix.f's per-task timespecs, a request and
\ a remainder of two cells each, a band because the engine bakes that file.
package OS-TASK-ABI
public
4 cells constant BYTES
REASON-ABI:END constant START
START BYTES + constant END
START constant REQ-OFF
REQ-OFF 2 cells + constant REM-OFF
;package

\ BLOCK-HEAP-ABI is src/core/block-heap.f's cells. HEAP-OFF is a header cell
\ of every region: the region's heap record, 0 until the region's first take.
\ LAST-OFF is another: the block of it the region holds back, 0 for none.
\ RECORDS-CELL is a header cell only main's region uses: the address of the
\ heap records' first chunk, 0 until the first take. Nothing uses the band
\ slot at START: a building hb whose heap record lies there still writes it.
package BLOCK-HEAP-ABI
public
1 cells constant BYTES
OS-TASK-ABI:END constant START
START BYTES + constant END
$3CC0 constant HEAP-OFF
$3CC8 constant LAST-OFF
$3CB8 constant RECORDS-CELL
;package

\ ARENA-SPARE-CELL is src/lib/arena.f's spare first chunk, 0 for none.
BLOCK-HEAP-ABI:END constant ARENA-SPARE-CELL

\ FS-PATH-ABI is the FS library's per-task path slots: one block, no band, so
\ no DATA offset grows with PATH-CAP. Offsets are from the block's base. First
\ ANSWERS cells, one for each public FS word but FD-LINKZ that answers a path,
\ 0 until that word's first call on the task takes its slot from the heap (fs.f
\ ANSWER); they share PATHZ's first page. The four buffers are FS's own; LINKZ
\ is FS:FD-LINKZ's answer.
package FS-PATH-ABI
public
PATH-CAP 1 + constant PATHZ-BYTES
PATH-CAP 1 + constant PATHZ2-BYTES
PATH-CAP constant ATOMIC-BYTES
PATH-CAP constant TMP-BYTES
35 constant LINKZ-BYTES         \ /proc/self/fd/, a sign, 19 digits and a NUL
9 constant ANSWERS
0 constant ANSWER-OFF
ANSWER-OFF ANSWERS 8 * + constant PATHZ-OFF
PATHZ-OFF PATHZ-BYTES + constant PATHZ2-OFF
PATHZ2-OFF PATHZ2-BYTES + constant ATOMIC-OFF
ATOMIC-OFF ATOMIC-BYTES + constant TMP-OFF
TMP-OFF TMP-BYTES + constant LINKZ-OFF
LINKZ-OFF LINKZ-BYTES + 7 + 8 / 8 * constant BYTES     \ on a cell
;package

\ OS-FILE-ABI is the Windows OS-FILE library's per-task block: its cells, then
\ each call's buffers at offsets from its base, each on a cell but WIDE-B.
package OS-FILE-ABI
public
\ The UTF-16 units of the longest Windows path, plus its NUL: PATH-CAP holds 3
\ bytes per unit.
PATH-CAP 3 / 1+ constant WIDE-UNITS
32 constant OVL-BYTES                   \ OVERLAPPED
24 constant OVL-EVENT                   \ OVERLAPPED's hEvent (minwinbase.h)
\ A full path of WIDE-UNITS behind 8 units of room for `\\?\UNC\`.
WIDE-UNITS 8 + 2 * constant DIR-BYTES
64 constant MAX-WAIT                    \ MAXIMUM_WAIT_OBJECTS
52 constant INFO-BYTES                  \ BY_HANDLE_FILE_INFORMATION
40 constant BASIC-BYTES                 \ FILE_BASIC_INFO
8 constant END-OF-FILE-BYTES            \ FILE_END_OF_FILE_INFO
8 constant TAG-BYTES                    \ FILE_ATTRIBUTE_TAG_INFO
4 constant GOT-BYTES                    \ a DWORD
8 constant POS-BYTES                    \ a LARGE_INTEGER
16 constant IOSB-BYTES                  \ IO_STATUS_BLOCK
16 constant FILE-MODE-INFO              \ FileModeInformation, a ULONG
\ FILE_SYNCHRONOUS_IO_ALERT and FILE_SYNCHRONOUS_IO_NONALERT.
$30 constant MODE-SYNCHRONOUS
997 constant ERROR-IO-PENDING
64 constant PIPE-NAME-BYTES
0 constant CAUSE-OFF
CAUSE-OFF 1 cells + constant ARMED-OFF
ARMED-OFF 1 cells + constant WRITES-OFF
WRITES-OFF 1 cells + constant SETTLED-OFF
SETTLED-OFF 1 cells + constant SLOT-OVLS-OFF
SLOT-OVLS-OFF MAX-WAIT OVL-BYTES * + constant EVENTS-OFF
EVENTS-OFF MAX-WAIT cells + constant PENDING-OFF
PENDING-OFF MAX-WAIT cells + constant IO-OVL-OFF
IO-OVL-OFF OVL-BYTES + constant OVL-OFF
OVL-OFF OVL-BYTES + constant DIR-BLOCK-OFF
DIR-BLOCK-OFF DIR-BYTES + 7 + 8 / 8 * constant INFO-OFF
INFO-OFF INFO-BYTES + 7 + 8 / 8 * constant BASIC-OFF
BASIC-OFF BASIC-BYTES + constant END-OF-FILE-OFF
END-OF-FILE-OFF END-OF-FILE-BYTES + constant TAG-OFF
TAG-OFF TAG-BYTES + constant GOT-OFF
GOT-OFF GOT-BYTES + 7 + 8 / 8 * constant POS-OFF
POS-OFF POS-BYTES + constant IOSB-OFF
IOSB-OFF IOSB-BYTES + constant PIPE-NAME-OFF
PIPE-NAME-OFF PIPE-NAME-BYTES + constant WIDE-A-OFF
WIDE-A-OFF WIDE-UNITS 2 * + 7 + 8 / 8 * constant RECORD-OFF
\ FILE_RENAME_INFO's 20 bytes before FileName, which is WIDE-B.
RECORD-OFF 20 + constant WIDE-B-OFF
WIDE-B-OFF WIDE-UNITS 2 * + 7 + 8 / 8 * constant END
: BYTES ( -- n ) HB-TARGET-WINDOWS? if END exit then 0 ;
;package

\ The frame write-entry and close-entry use on thread-pool threads: WriteFile's
\ five arguments in order, then what the call left, then the event set last.
package WRITE-ABI
public
0 constant HANDLE-OFF
8 constant DATA-OFF
16 constant LEN-OFF
24 constant MOVED-OFF
32 constant OVL-OFF
40 constant ANSWER-OFF                  \ WriteFile's BOOL
48 constant CAUSE-OFF                   \ GetLastError's code after it
56 constant DONE-OFF
64 constant BYTES
;package

\ A `defer NAME ( E )` in src/core/checker.f before the checker defines
\ `trust-decl` and `checker-defer` cannot register itself, so the Habu loop's
\ `defer` copies the qualified name and effect signature into a slot here;
\ DRAIN-PRETRUST, right after both, replays both registrations per slot, so
\ the table is empty after it. Overflow or an over-long name or sig dies
\ at declaration. The table sits after
\ the private engine bands, below DATA-START, so its growth never moves the
\ using ABI or the address-cell table. PD-TABLE-OFF is past the scaled-immediate range,
\ so slots use a computed base. Slot: [0]=name-len [8]=sig-len
\ [PD-NAME-OFF..)=name bytes [PD-SIG-OFF..)=sig bytes.
\ The table is empty whenever user source runs.
128 constant PD-CAP                         \ pending slots with room beyond the checker prefix
48 constant PD-NAME-CAP
64 constant PD-SIG-CAP
0  constant PD-NLEN-OFF                       \ in-slot: name length (u64)
8  constant PD-SLEN-OFF                       \ in-slot: sig length (u64)
16 constant PD-NAME-OFF                       \ in-slot: name bytes
PD-NAME-OFF PD-NAME-CAP + constant PD-SIG-OFF \ in-slot: sig bytes
PD-SIG-OFF PD-SIG-CAP + constant PD-SLOT      \ per-slot stride
8 constant PD-SLOTS-REL                       \ slots begin after the u64 band count cell

\ Fields of each evaluate frame: the package scope and using depth (PKGSNAP-USE)
\ as its text began, which a throw puts back.
0  constant PKGSNAP-CUR
8  constant PKGSNAP-PUB
16 constant PKGSNAP-PRI
24 constant PKGSNAP-PARENT
32 constant PKGSNAP-REC
40 constant PKGSNAP-USE
package PKGSNAP
public
\ FLOOR saves the open package's using floor (USE-PKG-SAVE-CELL): a REPL line may
\ close an earlier line's package and open another, which rewrites it.
48 constant FLOOR
;package


\ A fixed stack of public wordlist IDs plus a depth cell, the one count of live
\ usings: engine code owns
\ it (`using` pushes, `;using` pops, `package`/`;package` and the eval-frame
\ and REPL boundaries save and restore it), and the checker reads the same cell
\ through `data-base USE-DEPTH-CELL +`, so its package-name mirror
\ has no counter of its own to drift. The depth is 0 at rest:
\ usings are file-local and closed before seal.
16 constant USE-MAX                       \ concurrent `using` capacity (E-code on overflow)
\ A published engine ABI, not derived from the pending table's capacity.
$9C08 constant USE-BAND-OFF
USE-BAND-OFF          constant USE-DEPTH-CELL      \ live using depth (u64)
USE-BAND-OFF 8 +      constant USE-PKG-SAVE-CELL   \ depth saved at `package` open (`;package` restores)
USE-BAND-OFF 24 +     constant USE-WIDS-OFF        \ public-wid array base (USE-MAX u64 cells)
USE-WIDS-OFF USE-MAX cells + constant USE-BAND-END

package RELOC
public

\ Address-cell table: the DATA offset and kind of every cell declared
\ to hold an address. XT cells hold code-region addresses, DATA-pointer cells
\ addresses in the DATA heap. Membership is recorded where
\ the cell's kind is decided, never inferred from its contents (an integer can
\ hold any value).
\ A scratch pointer cell is a DATA-pointer entry that also carries bit 62: the
\ link writes it as null and never reads it, so a reader that knows only bit 63
\ treats it as a DATA pointer, never as an xt.
\ Only the cells of the image a build has open are declared, in that image's
\ table; an image saves none. The engine appends an identical declaration only
\ once and rejects one cell declared with two kinds. ADDRESS-CELLS' header and
\ first BOOT-CAP entries use this band, then grow into mmap.
65536 constant XTCELL-CAP
$8000000000000000 constant XTCELL-DATA-TAG
$4000000000000000 constant XTCELL-SCRATCH-TAG
$3FFFFFFFFFFFFFFF constant XTCELL-OFF-MASK
\ The $230000 bytes from USE-BAND-END, USER-BAND:NEXT-CELL first, hold main's task-variable area on
\ Wasm and nothing natively. A link rejects a target whose DATA-START lies below the table's end.
USE-BAND-END $230000 + constant XTCELL-N-CELL        \ live count of used entries
XTCELL-N-CELL 8 + constant XTCELL-TABLE-OFF
XTCELL-TABLE-OFF XTCELL-CAP cells + constant XTCELL-END

\ The largest offset from the open image's base at which a declared cell lies
\ whole; a cell after byte-sized data from `allot` may be unaligned.
DATA-SIZE 8 - constant XTCELL-OFF-MAX

;package

\ The application entry is outside compiler scratch storage. Zero preserves
\ ordinary hb CLI routing; a saved application calls this entry before input.
package APP-ENTRY
private EXPORT BOOT:data-base
EXPORT BOOT:xt!
public
$43A0 constant XT-CELL

: XT-CELL! ( [ -- renders parses creates nominal roots ] -- )
   data-base XT-CELL + xt! ;
;package

\ The checker overlay's replay scope: what an open overlay saved and restores
\ (HW, the highest NDICT a replay record reached); all zero when none is open.
package REPLAY-SCOPE
public
CB-END constant LATCH                               \ 0: no overlay open
LATCH CELL + constant HW
HW CELL + constant NDICT
NDICT CELL + constant CP
CP CELL + constant WIDN
WIDN CELL + constant CUR
CUR CELL + constant PKG-PUB
PKG-PUB CELL + constant PKG-PRI
PKG-PRI CELL + constant PKG-PARENT
PKG-PARENT CELL + constant PKG-REC
PKG-REC CELL + constant USE-DEPTH
USE-DEPTH CELL + constant USE-PKG-SAVE
USE-PKG-SAVE CELL + constant USE-WIDS
USE-WIDS USE-MAX cells + constant END
\ ENCLOSING: the enclosing package's four cells (ENCLOSING below), in its
\ order, saved and restored with the scope. It takes the cells after
\ ENCLOSING, which replay-close zeroes too.
$4310 constant ENCLOSING
\ PEND: PEND-CELL as replay-open found it, 0 for none; PEND-REC: a copy of
\ that record's DREC bytes, which end at APP-ENTRY:XT-CELL.
$4368 constant PEND
PEND CELL + constant PEND-REC
;package

\ Adds one per NDICT lowering, namespace-private and replay-private; cached
\ package answers key on it. record-wid! adds none: it never moves NAMESPACE-WL.
$42E8 constant DICT-CHANGES-CELL

\ While a part is open, the package it is a part of: that package's public
\ wid, private wid, parent wid and record, as PKG-PUB-CELL..PKG-REC-CELL held
\ them before the part opened; all four are 0 when no part is open. Only the
\ engine's own code and package-scope! write them.
package ENCLOSING
public
$42F0 constant PUB
PUB CELL + constant PRI
PRI CELL + constant PARENT
PARENT CELL + constant REC
REC CELL + constant END
;package

\ Nonzero while the open package was opened outside the buffer being read, so no
\ part opens; buffers, `package` and CHECKER-OVERLAY write it.
$4DD0 constant PKG-OUTSIDE-CELL

\ The section in force: 0 host, 1 target; `host` and `target` write it.
$4DD8 constant SECTION-CELL

RELOC:XTCELL-END constant PD-TABLE-OFF
PD-TABLE-OFF PD-SLOTS-REL + PD-CAP PD-SLOT * + constant PD-TABLE-END

\ Entries (text offset, source) for the runs EMIT-BCAP appends, ascending: a run
\ first drops the entries at or past BODYLEN. The source is the input-buffer offset
\ of the bytes a run copies, NONE for a run the buffer read lacks, or BUILT of
\ the offset of the token that built the run.
\ The entries live in the body text block after its text: entry i at
\ BODY-TEXT:BASE-CELL's base + cap + i * ENTRY-BYTES, the count at
\ BODY-TEXT:COUNT-CELL.
package BODY-SOURCE
public
16 constant ENTRY-BYTES             \ bytes per entry
-1 constant NONE
\ Its own inverse: BUILT of a built entry's source gives the offset back.
: BUILT ( n -- n ) -2 swap - ;
: BUILT? ( n -- bool ) NONE < ;
;package
\ DATA-START: the user DP heap's floor (DP-CHECK); all below is the engine's.
PD-TABLE-END constant DATA-START

package BOOT
private
\ The dictionary's range ends DATA and is sparse like the rest of it: the
\ records, growing up, then an occurrence number for each, then the profiler's
\ cells and its tables. A Wasm program has no records.
: DICT-BYTES ( -- n ) HB-TARGET-WASM? if 0 else $1000000000 then ;
\ The profiler's bytes for each record: a sample counter, an inclusive count, a
\ stamp, an ID's 40-byte record and an ordinal's ID.
72 constant PROF-REC-BYTES
\ The records the range holds, about 2^29: Maki's STEP import alone makes over
\ 65,536. The slot past the last is a `does>` clause's, written one past its
\ definer's before either is published; the slot past that is never written and
\ ends a scan of a full range.
DICT-BYTES PROF-STATE-BYTES - CELL - DREC 2 * -  DREC CELL + PROF-REC-BYTES + /  constant DICT-RECORDS
\ The offsets of the records and of their occurrence numbers in a DATA of n bytes.
: DICT-AT ( n -- n ) DICT-BYTES - ;
: OCC-AT ( n -- n ) DICT-AT  DICT-RECORDS 2 + DREC * + ;
\ The offsets from DATA-VA where the user's data starts and DP stops: a build lays the target's data between them.
\ A Wasm memory ends where an i32 address wraps, and DP stops short of that; the
\ distance is free, but each module states it, so a change changes every module.
: DATA-BOUNDS ( -- n n )
   DATA-START  DATA-SIZE HB-TARGET-WASM? if $100050 - else DICT-AT then ;
;package

\ The bytes below a build's image where a routed header store marks its cell:
\ DATA-START and the cell every such store sets.
DATA-START 8 + $FFFF + $10000 / $10000 * constant ROUTED-BYTES
\ The lowest start of a build's space in hb's data: its offset from hb's data-base.
$40000000 constant BUILD-OFF
