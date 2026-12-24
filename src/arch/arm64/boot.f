\ boot.f - the arm64 start-up at offset 0 of a product's code. Both start-ups
\ first fix glibc's trim threshold on Linux (HEAP-TRIM,). START, maps the
\ stacks and DATA and places the DATA image in it: on Linux it stores the
\ carrier's cell runs, then moves the carrier's bytes to each page run the
\ table names; on macOS it stores the table's cell runs. It adds the load
\ offset to each cell the DATA list names, writes the run-time cells and
\ branches to the kernel's CALL-EXIT,, which calls the entry the build stored.
\ ENGINE-START, first maps the code region, copies the record image into its
\ dictionary band and slides the record list, then builds the name index and
\ branches there to enter the engine's main. Its caller binds the tail's
\ labels.
HB-TARGET-ARM64? HB-TARGET-LINUX? HB-TARGET-MACOS? HB-TARGET-IOS? or or and ?TARGET
require src/core/exit-status.f
require src/lib/le.f
require src/lib/string.f
require src/arch/arm64/asm.f
require src/arch/arm64/icode.f
require src/arch/arm64/mnem.f
require src/habu/layout.f
require src/habu/xref.f
require src/habu/code.f

HB-TARGET-LINUX? [if]
   require src/os/fixed-layout.f
   require src/os/linux/elf.f
   require src/os/linux-aarch64/sys.f
[then]
HB-TARGET-MACOS? HB-TARGET-IOS? or [if] require src/os/macos-aarch64/sys.f [then]

require src/os/script-argv.f
require src/habu/rt.f
require src/habu/crash.f

HB-TARGET-LINUX? [if]
   require src/os/linux-aarch64/proc-watch.f
   require src/os/linux-aarch64/proc-control.f
[then]
HB-TARGET-MACOS? HB-TARGET-IOS? or [if]
   require src/os/macos-aarch64/proc-watch.f
   require src/os/macos-aarch64/proc-control.f
[then]

require src/habu/habu1.f
require src/habu/fdio.f
require src/habu/habu2.f

package A64BOOT
using A64ASM
using A64ICODE
using CRASH
using ENGINE-EMIT
using SYSCALL
EXPORT CODE:START-CELL
EXPORT CODE:END-CELL

\ x9 = the runtime address of the boot's first word, which is code offset 0.
: TEXT-BASE, ( label -- ) 9 swap ADR, ;

\ rd = text base + label's offset; x9 holds the text base.
: TEXT-AT, ( n label -- )
   {: rd:n l:label :}
   rd l LOFF,  rd 9 rd ADD, ;


\ Store each cell run [off][n][n cells] in [x1, x2) at DATA + off, x3 the
\ target and x4 the cells left; DATA outside the runs keeps what it holds.
: STORE-RUNS, ( -- )
   LBL LBL LBL {: more:label each:label done:label :}
   more LBL,  1 2 CMP,  C-CS done BCOND,
      3 1 0 LDR,  4 1 8 LDR,  1 1 16 ADDI,  3 XREG-RBASE 3 ADD,
      each LBL,  4 more CBZ,
         5 1 0 LDR,  5 3 0 STR,
         1 1 8 ADDI,  3 3 8 ADDI,  4 4 1 SUBI,  each B,
   done LBL, ;

HB-TARGET-LINUX? [if]
\ The cell runs the table's last record [from][to] names are stored before any
\ page run moves, since a move takes their pages. A failed move dies.
: PLACE-RUNS, ( label label label -- )
   {: text0:label start:label end:label :}
   LBL LBL LBL {: more:label moved:label done:label :}
   text0 TEXT-BASE,
   7 end TEXT-AT,  7 7 16 SUBI,
   10 FIXED-LAYOUT:CARRIER-VA LIT64,
   1 7 0 LDR,  2 7 8 LDR,  1 1 10 ADD,  2 2 10 ADD,
   STORE-RUNS,
   6 start TEXT-AT,
   more LBL,  6 7 CMP,  C-CS done BCOND,
      11 6 0 LDR,  1 6 8 LDR,  6 6 16 ADDI,  11 XREG-RBASE 11 ADD,
      0 10 0 ADDI,  2 1 0 ADDI,  3 MREMAP-MOVE-FIXED MOVZ,  4 11 0 ADDI,
      NR-MREMAP SYS,
      0 11 CMP,  C-EQ moved BCOND,
         s" hb: moving the image's data into the fixed data region failed; mremap answered:"
         EXIT-STATUS:SYSTEM 0 DIE-LINE-VALUE,
      moved LBL,
      10 10 1 ADD,  more B,
   done LBL, ;

\ mallopt(M_TRIM_THRESHOLD, ELF:HEAP-TRIM-BYTES) through the GOT, the process's
\ first act, before any thread allocates (elf.f says why). sp is the initial
\ one, 16-byte aligned; x0 and the other registers a C call clobbers hold
\ nothing yet. mallopt answers 1 for a known option, so its answer is dropped.
: HEAP-TRIM, ( label -- )
   {: text0:label :}
   text0 TEXT-BASE,  16 9 0 ADDI,  s" mallopt" SLOT-AT,
   0 0 MOVN,  1 ELF:HEAP-TRIM-BYTES LIT64,  16 FOREIGN-BLR, ;
[then]

HB-TARGET-MACOS? HB-TARGET-IOS? or [if]
\ The table [start, end) is cell runs.
: PLACE-RUNS, ( label label label -- )
   {: text0:label start:label end:label :}
   text0 TEXT-BASE,
   1 start TEXT-AT,  2 end TEXT-AT,
   STORE-RUNS, ;

\ macOS's malloc returns free memory itself: nothing to set.
: HEAP-TRIM, ( label -- ) drop ;
[then]


\ x24 holds the cell's offset. The high bit marks a DATA-relative
\ value instead of a linked code address. x21 is the text slide and
\ base the actual DATA base. Desktop lists contain only code addresses.
: RELOCATE-CELL, ( n -- )
   {: base:n :}
   HB-TARGET-IOS? if
      LBL LBL {: code:label stored:label :}
      10 24 63 LSRI,
      24 24 RELOC:XTCELL-OFF-MASK ANDI,
      24 base 24 ADD,
      25 24 0 LDR,
      10 code CBZ,
      25 25 base ADD, stored B,
      code LBL, 25 25 21 ADD,
      stored LBL, 25 24 0 STR, exit
   then
   24 base 24 ADD,
   25 24 0 LDR, 25 25 21 ADD, 25 24 0 STR, ;

\ x21 = text base - the address the code is linked at, added to the cell at
\ base + off for each u64 off in [x22, x23); base is a register SLIDE-AT, keeps.
: SLIDE-AT, ( n label label label n -- )
   {: linked:n text0:label start:label end:label base:n :}
   LBL LBL {: more:label done:label :}
   text0 TEXT-BASE,
   10 linked LIT64,  21 9 10 SUB,
   22 start TEXT-AT,  23 end TEXT-AT,
   more LBL,  22 23 CMP,  C-CS done BCOND,
      24 22 0 LDR,  base RELOCATE-CELL,
      22 22 8 ADDI,  more B,
   done LBL, ;

: SLIDE, ( n label label label -- ) XREG-RBASE SLIDE-AT, ;


\ Copy the record image [start, end) to x16, the dictionary band's alias, a
\ record at a time, NDICT counting them.
: COPY-RECORDS, ( label label label -- )
   {: text0:label start:label end:label :}
   LBL LBL {: more:label done:label :}
   text0 TEXT-BASE,
   1 start TEXT-AT,  2 end TEXT-AT,
   NDICT 0 MOVZ,
   more LBL,  1 2 CMP,  C-CS done BCOND,
      DREC 0 ?do  3 1 i LDR,  3 16 i STR,  8 +loop
      1 1 DREC ADDI,  16 16 DREC ADDI,  NDICT NDICT 1 ADDI,  more B,
   done LBL, ;


: RUNTIME-CELLS, ( -- )
   XDS XREG-RBASE STACK-ABI:BASE-CELL STR,
   7 STACK-ABI:BOOT-BYTES LIT64,  7 XREG-RBASE STACK-ABI:CAP-CELL STR,
   HB-TARGET-IOS? if XREG-RBASE XREG-RBASE BOOT:MAIN-BASE-CELL STR, then
   13 XREG-RBASE ARGC-CELL STR,  14 XREG-RBASE ARGV-CELL STR,  15 XREG-RBASE ENVP-CELL STR, ;


\ The process's entry: the heap's trim threshold, argc/argv/envp into x13-x15,
\ which RUNTIME-CELLS, keeps, the crash handler's stack and the boot data stack
\ (x19).
: ENTRY, ( label -- )
   {: text0:label :}
   ASM-LEN 0<> if s" boot: the start-up must sit at code offset 0" EXIT-STATUS:INTERNAL die then
   text0 LBL,
   text0 HEAP-TRIM,
   EM-ENTRY-ARGS
   C-SIGNAL-STACK
   STACK-ABI:BOOT-BYTES XDS STACK-GUARD:EMIT-MAP ;

\ Map DATA (x20), place its runs and slide the listed code addresses (Linux
\ lists none); the text size comes from the header the slid RBASE-CELL finds.
: DATA, ( n label label label label label -- )
   {: linked:n text0:label image:label image-end:label list:label list-end:label :}
   HB-TARGET-IOS? if
      XREG-RBASE 0 MAIN-ADDRESS,
   else
      EM-MMAP-DATA-REGION  XREG-RBASE 0 0 ADDI,
   then
   text0 image image-end PLACE-RUNS,
   linked text0 list list-end SLIDE,
   RUNTIME-CELLS,
   EM-TEXT-SIZE ;

: STACKS, ( label -- )
   {: text0:label :}
   EM-FRAME-STACKS
   text0 TEXT-BASE,  11 LCRASHH LABEL@ TEXT-AT,  G-INSTALL-CRASH-X11 ;

\ SIGTRAP repointed from the crash handler at the breakpoint handler; an
\ engine's only (a stripped program has no breakpoints).
: TRAP, ( label -- )
   {: text0:label :}
   text0 TEXT-BASE,  11 LTRAPH LABEL@ TEXT-AT,
   11 SIGACT-SIGINFO C-SIGACTION-FRAME  C-SIGACTION-TICK-HELD
   5 INSTALL-SIGACT  C-SIGACTION-FRAME-DONE ;

\ The persistent breakpoints' trampolines at the live code's start, stored as
\ BRK words through the region's RW alias (x17 = alias - base), their address in
\ BPTRAMP-CELL; CP starts after them.
: TRAMPOLINES, ( -- )
   9 CP 0 ADDI,  9 XREG-RBASE BPTRAMP-CELL STR,
   10 $D4200000D4200000 LIT64,  11 CP 17 ADD,
   BREAKPOINT:BYTES 0 ?do 10 11 i STR, 8 +loop
   CP CP BREAKPOINT:BYTES ADDI, ;


public

\ Calls the entry the build stored in the cell, then exits through the exit
\ hook. The kernel holds it, where the start-up's last branch goes.
: CALL-EXIT, ( n -- )
   {: cell:n :}
   9 XREG-RBASE cell LDR,  9 BLR,
   0 0 MOVZ,  LEXITHOOK LABEL@ BL,  OS-EXIT, ;

\ A stripped program's start-up: the code's linked address, then the DATA
\ image's and list's start and end labels, and the kernel's CALL-EXIT, it
\ branches to. It has no records and an empty code region at the text's end,
\ so every xt is below CP and needs no ISB.
: START, ( n label label label label label -- )
   {: linked:n image:label image-end:label list:label list-end:label entry:label :}
   LBL {: text0:label :}
   text0 ENTRY,
   NDICT 0 MOVZ,
   linked text0 image image-end list list-end DATA,
   DBASE XREG-RBASE RBASE-CELL LDR,  9 XREG-RBASE TEXT-SIZE-CELL LDR,
   DBASE DBASE 9 ADD,  CP DBASE 0 ADDI,
   CP XREG-RBASE START-CELL STR,  CP XREG-RBASE END-CELL STR,
   text0 STACKS,
   entry B,  A64ICODE:DATA-AFTER, ;

\ An engine's start-up: START,'s labels but the last, then the record image's
\ and the record list's start and end and the kernel's CALL-EXIT, it branches
\ to; x17 keeps alias - base for REGION-ALIAS:DELTA-CELL.
: ENGINE-START, ( n label label label label label label label label label -- )
   {: linked:n image:label image-end:label list:label list-end:label
      recs:label recs-end:label rlist:label rlist-end:label entry:label :}
   LBL {: text0:label :}
   text0 ENTRY,
   text0 TEXT-BASE,  XREG-RBASE 9 0 ADDI,
   EM-MMAP-CODE-REGION                      \ x0 = the region's base
   DBASE 0 0 ADDI,
   CP DBASE 0 ADDI,  5 DICT-SIZE LIT64,  CP CP 5 ADD,
   17 21 0 ADDI,
   16 DBASE 17 ADD,  text0 recs recs-end COPY-RECORDS,
   16 DBASE 17 ADD,  linked text0 rlist rlist-end 16 SLIDE-AT,
   linked text0 image image-end list list-end DATA,
   17 XREG-RBASE REGION-ALIAS:DELTA-CELL STR,
   9 SP 0 ADDI,  9 XREG-RBASE MAIN-STACK-TOP-CELL STR,
   9 CB-SELF,  9 XREG-RBASE MAIN-THREAD-CELL STR,
   DBASE XREG-RBASE DBASE-CELL STR,
   CP XREG-RBASE START-CELL STR,
   9 REGION LIT64,  9 DBASE 9 ADD,  9 XREG-RBASE END-CELL STR,
   TRAMPOLINES,
   EM-DEF-OCC:LINIT LABEL@ BL,
   text0 STACKS,  text0 TRAP,
   ENGINE-EMIT:LHIDXBUILD A64ICODE:LABEL@ A64ICODE:BL,                    \ Maps the index, keys [0, NDICT)
   entry B,  A64ICODE:DATA-AFTER, ;

;using
;using
;using
;using
;using
;package
