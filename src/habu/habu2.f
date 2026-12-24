\ habu2.f — engine-builder part 2: the kernel's routines (definition writers,
\ snapshot relocation, compile-error tails), the primitive sections and kernel
\ emission. Needs habu1.f (part 1). Emission is split into phase words sharing
\ label VARIABLES (a giant single word would need dozens of locals); emission
\ order is stable so the self-rebuild reaches a fixpoint.
\
\ A does> clause gets a record of its own. LDOESPATCH patches the created
\ word's RET into `b D`, D inside the defining word's body. As a record, D is an
\ entry resolved by name like every BL; a name plus byte delta is rejected, since
\ a branch must not depend on a callee's interior. The record overlaps
\ its parent's span and trims nothing: the inliner, the snapshot and the size
\ census read that span. Its name is the parent's plus `;does`: the parent's
\ name is the only identity two engines spell alike (a `:` would make it
\ package-qualified). Its WID is the parent's, so the clause is as public as
\ its word. Its slot is &dict[NDICT+1], above the parent's pending slot; one
\ publish counts both and every abandon path leaves both uncounted.
\
\ The replay overlay: six primitives typed only for package CHECKER-OVERLAY.
\ replay-open saves the scope into the REPLAY-SCOPE band and replay-close puts
\ it back, so no caller hands the engine a state to restore; the one mark a
\ caller hands, replay-widn!'s, the band bounds below. A pending definition is
\ part of the scope: replay-open moves its record out of slot NDICT, which the
\ first replay record takes, and clears PEND-CELL; replay-close puts the record
\ back in slot NDICT and PEND-CELL back. Both reject such a definition while a
\ task is live: a live task keeps the overlay's code, which would split the
\ definition's body. While the latch is set, replay-record and namespace-record
\ raise HW as they publish. The owner publishes through nothing else, nothing
\ while a definition is pending, and lowers NDICT only by its own rollback, so
\ [the saved NDICT, HW) is the overlay's and a record above HW is another
\ writer's. Every other record or wid writer dies while the latch is set, so a
\ definition pends in an open overlay only through a raw store to PEND-CELL,
\ which reaches the pending-definition rejections, as a raw ndict! reaches the
\ HW one.
require src/core/exit-status.f
require src/lib/fmt.f
require src/habu/address-cells.f
require src/compiler/fixed-body.f
require src/arch/arm64/icode.f
require src/arch/arm64/asm.f
require src/arch/arm64/mnem.f
require src/habu/crash.f
require src/habu/habu1.f
require src/habu/primitive-registry.f
require src/habu/rt.f
HB-TARGET-LINUX? [if]
   require src/os/linux-aarch64/sys.f
[then]
HB-TARGET-MACOS? HB-TARGET-IOS? or [if]
   require src/os/macos-aarch64/sys.f
[then]
using A64ASM
using A64ICODE
using CRASH
using RT
using SYSCALL

using ENGINE-EMIT

package ENGINE-EMIT
public
variable LTRAPH  variable LBPH  variable LBPSH  variable LBPWH  variable LBPCONT
variable LOPENNL
public
variable LUNCAUGHT   variable LUNCMSG   \ uncaught-top-level-throw reporter + its fd-2 message
private
variable LUNCRPT   variable LUNCPOS   variable LUNCLOOP   variable LUNCDONE   \ reporter branch + itoa labels
: UNCMSG$ ( -- str )   s" hb: uncaught throw code " ;
: UNCMSG-LEN ( -- n )   UNCMSG$ STR:LEN ;
public

variable LFLOORREC   \ the underdepth throw for a data access below the base

variable LCOMPILEDIE   \ the die sites' tail, x0 = code: ends their line, then throws x0 inside a text, else exits x0
variable LPLACE        \ the place writer each die site calls after its class head
;package
\ Snapshot relocation labels and messages. This file compiles on a product
\ engine, where no source reopens a baked package, so the emitter's half of
\ snapshot relocation is its own package.
package RELOC-EMIT
public
variable LMARK      \ declare one DATA cell as holding a region address
variable LPTRMARK   \ declare one DATA cell as holding a DATA pointer
variable LSCRATCHMARK \ declare one DATA cell as a scratch pointer, saved as null
variable LROOM      \ make room for more declarations in one cell's table

;package

package ENGINE-EMIT
public

variable LPLACEEND            \ ": " — what LPLACE writes after <path> or <path>:<line>
private
: PLACEEND$ ( -- str )   s" : " ;
: PLACEEND-LEN ( -- n )   PLACEEND$ STR:LEN ;

create BPH-KW 104 c, 97 c, 98 c, 117 c, 45 c, 98 c, 112 c, 58 c, 10 c,   \ habu-bp:\n
here BPH-KW - constant BPH-LEN
create BPCONT-KW 104 c, 97 c, 98 c, 117 c, 45 c, 98 c, 112 c, 45 c, 99 c, 111 c, 110 c, 116 c, 58 c, 10 c,
here BPCONT-KW - constant BPCONT-LEN
create BPS-KW 104 c, 97 c, 98 c, 117 c, 45 c, 98 c, 112 c, 45 c, 115 c, 116 c, 97 c, 99 c, 107 c, 58 c, 10 c,
here BPS-KW - constant BPS-LEN
create BPW-KW 104 c, 97 c, 98 c, 117 c, 45 c, 98 c, 112 c, 45 c, 119 c, 97 c, 116 c, 99 c, 104 c, 58 c, 10 c,
here BPW-KW - constant BPW-LEN
create NL-KW 10 c,
public
here NL-KW - constant NL-LEN

private
: C-TRAP-MCTX>R9 ( -- )
   HB-TARGET-LINUX? IF 9 2 LINUX-UC-MCTX-OFF ADDI, exit THEN
   9 4 MCTX-OFF LDR, ;

: C-MCTX-PC>R10 ( -- )
   HB-TARGET-LINUX? IF 10 9 LINUX-MCTX-PC-OFF LDR, exit THEN
   10 9 MACOS-MCTX-PC-OFF LDR, ;

: C-MCTX-X19>R12 ( -- )
   HB-TARGET-LINUX? IF 12 9 LINUX-MCTX-X19-OFF LDR, exit THEN
   12 9 MACOS-MCTX-X19-OFF LDR, ;
;package

\ The `habu-bp-lr:` line: its label, bytes and the read of the interrupted x30
\ from the signal mcontext. The handler's own x30 is overwritten (LHEX is a BL)
\ before the first number reaches fd 2.
package BP-CALLER
public
variable LBPLH
create BPL-KW 104 c, 97 c, 98 c, 117 c, 45 c, 98 c, 112 c, 45 c, 108 c, 114 c, 58 c, 10 c,   \ habu-bp-lr:\n
here BPL-KW - constant BPL-LEN

: C-MCTX-LR>R9 ( -- )
   HB-TARGET-LINUX? IF 9 9 LINUX-MCTX-LR-OFF LDR, exit THEN
   9 9 MACOS-MCTX-LR-OFF LDR, ;
;package

package ENGINE-EMIT
: C-BP-HIT-SAVE ( -- )
   SP SP 80 SUBI,
   1 SP 0 STR,  4 SP 8 STR,  5 SP 16 STR,
   9 SP 24 STR,  10 SP 32 STR,  8 SP 40 STR,
   14 8 16 LDR,  14 14 1 ADDI,  14 8 16 STR,
   15 8 24 LDR,  12 15 1 LSRI,
   \ Control 2 is a one-shot continuation observation, not a skipped hit.
   15 2 CMPI,  12 31 12 C-EQ CSEL, ;

: C-BP-STACK-RANGE ( -- )
   14 XREG-RBASE STACK-ABI:BASE-CELL LDR,
   9 SP 24 LDR,  C-MCTX-X19>R12
   12 SP 56 STR,  17 14 0 ADDI, ;

HB-TARGET-LINUX? [if]
\ x10 = the FP/SIMD record of the sigcontext at x9, 0 when it has none; the
\ kernel always gives one. The walk stops, with none, at the area's end or a
\ record size below 16, so no frame makes it loop or read past the area.
\ Clobbers x11 to x13.
: C-MCTX-FPSIMD>R10 ( -- )
   LBL {: next:label :}  LBL {: found:label :}  LBL {: none:label :}
   10 9 LINUX-MCTX-RESERVED-OFF ADDI,  12 FPSIMD-MAGIC LIT64,
   13 LINUX-MCTX-RESERVED-SIZE LIT64,  13 10 13 ADD,
   next LBL,
   10 13 CMP,  C-CS none BCOND,
   11 10 0 LDRW,  11 none CBZ,  11 12 CMP,  C-EQ found BCOND,
   11 10 4 LDRW,  11 16 CMPI,  C-CC none BCOND,
   10 10 11 ADD,  next B,
   none LBL,  10 0 MOVZ,
   found LBL, ;

\ A continuation hit's lines: the thread, the interrupted sp, x9 to x15, then
\ d16 to d22, where a float result comes back.
: C-BP-CONT-CONTEXT ( -- )
   LBL {: skip:label :}
   8 SP 40 LDR,  15 8 24 LDR,  15 2 CMPI, C-NE skip BCOND,
   1 LBPCONT LABEL@ ADR,  0 2 MOVZ,  2 BPCONT-LEN MOVZ, NR-WRITE SYS,
   NR-GETTID SYS, 9 0 0 ADDI, LHEX LABEL@ BL,
   9 SP 24 LDR,  9 9 LINUX-MCTX-SP-OFF LDR, LHEX LABEL@ BL,
   ENGINE-GPR:A64-PASS 0 ?do
      9 SP 24 LDR, 9 9 LINUX-MCTX-X0-OFF ENGINE-GPR:A64-PASS0 i + 8 * + LDR,
      LHEX LABEL@ BL,
   loop
   9 SP 24 LDR,  C-MCTX-FPSIMD>R10  10 SP 64 STR,  10 skip CBZ,
   ENGINE-GPR:A64-PASS 0 ?do
      9 SP 64 LDR,  9 9 FPSIMD-VREGS-OFF ENGINE-FPR:A64-FPASS0 i + 16 * + LDR,
      LHEX LABEL@ BL,
   loop
   skip LBL, ;
[then]
HB-TARGET-LINUX? 0= [if]
: C-BP-CONT-CONTEXT ( -- ) ;
[then]

: C-BP-PRINT-HIT ( -- )
   LBL {: empty:label :}
   1 LBPH LABEL@ ADR,  0 2 MOVZ,  2 BPH-LEN MOVZ,  NR-WRITE SYS,
   9 SP 32 LDR,  LHEX LABEL@ BL,
   \ An empty interrupted stack has no top cell to print.
   C-BP-STACK-RANGE
   12 17 CMP, C-EQ empty BCOND,
   9 12 8 SUBI,  9 9 0 LDR,  LHEX LABEL@ BL,
   empty LBL,
   1 BP-CALLER:LBPLH LABEL@ ADR,  0 2 MOVZ,  2 BP-CALLER:BPL-LEN MOVZ,  NR-WRITE SYS,
   9 SP 24 LDR,  BP-CALLER:C-MCTX-LR>R9  LHEX LABEL@ BL,
   C-BP-CONT-CONTEXT
   1 LBPSH LABEL@ ADR,  0 2 MOVZ,  2 BPS-LEN MOVZ,  NR-WRITE SYS, ;

: C-BP-WATCH-HEAD ( -- )
   1 LBPWH LABEL@ ADR,  0 2 MOVZ,  2 BPW-LEN MOVZ,  NR-WRITE SYS,
   6 XREG-RBASE BPWN-CELL LDR,  7 XREG-RBASE BPWBASE-CELL LDR,
   17 0 MOVZ, ;

: C-BP-WATCH-ENTRY ( -- )
   22 17 3 LSLI,  22 7 22 ADD,  23 22 0 LDR,
   9 23 0 ADDI,  LHEX LABEL@ BL,
   9 23 0 LDR,  LHEX LABEL@ BL,
   17 17 1 ADDI, ;

: C-BP-RESTORE-ONESHOT ( -- )
   8 SP 40 LDR,  11 8 0 LDR,  12 8 8 LDR,
   13 XREG-RBASE REGION-ALIAS:DELTA-CELL LDR,  13 11 13 ADD,  12 13 0 STRW,
   9 11 0 ADDI,  LFLUSH LABEL@ BL,
   8 SP 40 LDR,  12 0 MOVZ,  12 8 0 STR, ;

: C-MCTX-PC<R12 ( -- )
   HB-TARGET-LINUX? IF 12 9 LINUX-MCTX-PC-OFF STR, exit THEN
   12 9 MACOS-MCTX-PC-OFF STR, ;

\ The slot's index is its offset in BPTAB over 32 bytes.
: C-BP-TRAMP ( -- )
   14 8 XREG-RBASE SUB,  15 BPTAB-OFF LIT64,  14 14 15 SUB,  14 14 5 LSRI,
   15 BREAKPOINT:TRAMP MOVZ,  14 14 15 MUL,
   12 XREG-RBASE BPTRAMP-CELL LDR,  12 12 14 ADD,
   9 SP 24 LDR,  C-MCTX-PC<R12 ;

\ A persistent slot resumes at its trampoline, a one-shot one on its entry.
: C-BP-RESUME ( -- )
   LBL LBL {: tramp:label done:label :}
   8 SP 40 LDR,  15 8 24 LDR,  15 15 1 ANDI,  15 tramp CBNZ,
   C-BP-RESTORE-ONESHOT
   done B,
   tramp LBL,
   C-BP-TRAMP
   done LBL, ;

: C-BP-SCAN ( label label label label -- )
   {: tno:label bscan:label bnext:label bhit:label :}
   6 BREAKPOINT:SLOTS MOVZ,  7 0 MOVZ,
   bscan LBL,
      7 6 CMP,  C-GE tno BCOND,
      8 7 5 LSLI,  14 BPTAB-OFF LIT64,  8 8 14 ADD,  8 XREG-RBASE 8 ADD,
      13 8 0 LDR,  13 bnext CBZ,
      10 13 CMP,  C-EQ bhit BCOND,
      bnext LBL,  7 7 1 ADDI,  bscan B, ;

: C-BP-STACK-DUMP ( label label -- )
   {: sdump:label sdone:label :}
   sdump LBL,
      14 SP 56 LDR,  17 14 CMP,  C-CS sdone BCOND,
      9 17 0 LDR,  17 SP 48 STR,  LHEX LABEL@ BL,
      17 SP 48 LDR,  17 17 8 ADDI,  sdump B,
   sdone LBL, ;

: C-BP-WATCH-DUMP ( label label -- )
   {: wloop:label wdone:label :}
   6 XREG-RBASE BPWN-CELL LDR,  6 wdone CBZ,
   7 XREG-RBASE BPWBASE-CELL LDR,  7 wdone CBZ,
   C-BP-WATCH-HEAD
   wloop LBL,
      17 6 CMP,  C-GE wdone BCOND,
      C-BP-WATCH-ENTRY  wloop B,
   wdone LBL, ;

\ LTRAPH, the trap signal entry: a BPTAB hit past its skip count is reported,
\ and every hit is resumed; any other trap falls through to the crash dump with
\ x2/x4 untouched.
: EMIT-TRAPH ( -- )
   LBL {: end:label :}
   s" (BP-HANDLER)" LTRAPH LABEL@ LABEL>N end LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   LTRAPH LABEL@ LBL,
   LBL {: tno :}
   C-TRAP-MCTX>R9
   C-MCTX-PC>R10
   LBL {: bscan :}  LBL {: bnext :}  LBL {: bhit :}
   LBL {: sdump :}  LBL {: sdone :}  LBL {: wloop :}  LBL {: wdone :}
   LBL {: resume :}
   tno bscan bnext bhit C-BP-SCAN
   \ slot layout: +0 addr  +8 saved-instr  +16 hits  +24 ctrl(skip<<1 | persist)
   bhit LBL,                                         \ x8=&slot x9=mctx x10=pc
   C-BP-HIT-SAVE                                     \ x15=ctrl  x12=skip
   14 12 CMP,  C-LS resume BCOND,                    \ hits <= skip -> silent
   C-BP-PRINT-HIT
   C-BP-STACK-RANGE
   sdump sdone C-BP-STACK-DUMP
   wloop wdone C-BP-WATCH-DUMP
   resume LBL,
   C-BP-RESUME
   0 A64ICODE:SP 8 A64ICODE:LDR,  1 A64ICODE:SP 0 A64ICODE:LDR,  2 A64ICODE:SP 16 A64ICODE:LDR,  A64ICODE:SP A64ICODE:SP 80 A64ICODE:ADDI,
   SYSCALL:NR-SIGRETURN SYSCALL:SYS,                                 \ sigreturn(uctx, infostyle, token)
   tno A64ICODE:LBL,
   CRASH:LCRASHH A64ICODE:LABEL@ A64ICODE:B,
   end A64ICODE:LBL,
   LBPH A64ICODE:LABEL@  BPH-KW BPH-LEN >str A64ICODE:DATA-AFTER
   BP-CALLER:LBPLH A64ICODE:LABEL@  BP-CALLER:BPL-KW BP-CALLER:BPL-LEN >str A64ICODE:DATA-AFTER
   LBPSH A64ICODE:LABEL@  BPS-KW BPS-LEN >str A64ICODE:DATA-AFTER
   LBPCONT A64ICODE:LABEL@ BPCONT-KW BPCONT-LEN >str A64ICODE:DATA-AFTER
   LBPWH A64ICODE:LABEL@  BPW-KW BPW-LEN >str A64ICODE:DATA-AFTER
   LOPENNL A64ICODE:LABEL@  NL-KW NL-LEN >str A64ICODE:DATA-AFTER
   LUNCMSG A64ICODE:LABEL@  UNCMSG$ A64ICODE:DATA-AFTER                  \ LUNCAUGHT appends the signed code + newline
   LPLACEEND A64ICODE:LABEL@  PLACEEND$ A64ICODE:DATA-AFTER
   A64ICODE:DATA-AFTER, ;

: C-TARGET-UNKNOWN ( -- )
   s" hb: unknown target" EXIT-STATUS:INTERNAL die ;

private

\ Write the span x1, x2 to fd 1 and go to done; a write that fails or takes no
\ byte throws E-FS-IO with its errno, or 0, in ERRNO-OFF. The span waits in x11
\ and x12, which a syscall keeps: Darwin's second result lands in x1.
: TERMINAL-OUT, ( label -- ) {: done:label :}
   LBL LBL LBL {: next:label failed:label lost:label :}
   11 1 0 ADDI,  12 2 0 ADDI,
   next LBL,
   12 done CBZ,
   0 1 MOVZ,  1 11 0 ADDI,  2 12 0 ADDI,  NR-WRITE SYS,
   C-CS failed BCOND,
   10 0 MOVZ,  0 lost CBZ,
   11 11 0 ADD,  12 12 0 SUB,  next B,
   failed LBL,
   SYS-ERRNO,
   lost LBL,
   10 XREG-RBASE FS-ABI:ERRNO-OFF STR,
   9 E-FS-IO LIT64,  9 G-PUSH  BTHROW ;

\ (GENIO-OUT) ( x0 = device handle, x1 = span address, x2 = length ): handle 0
\ and a busy funnel write fd 1. The catch frame a throw reaches puts the guard
\ and the active device back, so nothing here does.
: EMIT-GENIO-OUT ( -- )
   LBL LBL LBL {: term:label done:label end:label :}
   s" (GENIO-OUT)" LGENIOOUT LABEL@ LABEL>N end LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   LGENIOOUT LABEL@ LBL,
   RECORD-OPEN,  SP SP $10 SUBI,
   0 term CBZ,
   9 XREG-RBASE GENIO-ABI:BUSY-CELL LDR,  9 term CBNZ,
   9 XREG-RBASE GENIO-ABI:WRITE-CELL LDR,
   10 XREG-RBASE GENIO-ABI:ACTIVE-CELL LDR,  10 SP 0 STR,     \ save the caller's active device
   0 XREG-RBASE GENIO-ABI:ACTIVE-CELL STR,                    \ the write runs for this one
   10 1 MOVZ,  10 XREG-RBASE GENIO-ABI:BUSY-CELL STR,
   1 G-PUSH  2 G-PUSH
   9 BLR,
   10 0 MOVZ,  10 XREG-RBASE GENIO-ABI:BUSY-CELL STR,
   10 SP 0 LDR,  10 XREG-RBASE GENIO-ABI:ACTIVE-CELL STR,
   done B,
   term LBL,
   done TERMINAL-OUT,
   done LBL,
   SP SP $10 ADDI,  RECORD-CLOSE,
   RET,
   end LBL, ;

;package

package ENGINE-EMIT
private
: RECWPUB$ ( -- str )      s" rec-wide-publish" ;
;package

\ The baked `trust-raw` and `trust-decl` strings a missing checker word names.
package KWDATA

public

variable LKWTRUSTRAW
: TRUSTRAW$ ( -- str )   s" trust-raw" ;

variable LKWTRUSTDECL
: TRUSTDECL$ ( -- str )   s" trust-decl" ;

: EMIT ( -- )
   LKWTRUSTDECL LABEL@ LBL, TRUSTDECL$ BYTES,      LKWTRUSTRAW LABEL@ LBL, TRUSTRAW$ BYTES, ;

;package

package ENGINE-EMIT

public

: C-EXIT-LABEL ( ^n n -- ) {: msg:^ len:n :}
   0 2 MOVZ,  1 msg LABEL@ ADR,  2 len MOVZ,  NR-WRITE SYS,
   0 2 MOVZ,  1 LOPENNL LABEL@ ADR,  2 NL-LEN MOVZ,  NR-WRITE SYS,
   0 EXIT-STATUS:INTERNAL MOVZ,  OS-EXIT, ;

\ Push the pending definition's name, the body text's first token (DEF-TKA
\ is stale once a multi-line body refills the reader); x11 is left alone.
\ The token is PKG:tail, so the checker's symbol is ( pkg, tail ) PUBLIC.
: C-PUSH-DREC-NAME ( -- )
   LBL LBL {: scan:label done:label :}
   9 XREG-RBASE BODY-TEXT:BASE-CELL LDR,      \ x9 = name start (body text base)
   10 0 MOVZ,                           \ x10 = name length
   12 XREG-RBASE BODYLEN-CELL LDR,            \ x12 = body length bound (fail-closed)
   scan LBL,
      10 12 CMP,  C-GE done BCOND,
      13 9 10 ADD,  13 13 0 LDRB,       \ x13 = name[x10]
      13 $20 CMPI,  C-EQ done BCOND,    \ the seeded trailing space ends the name
      13 done CBZ,
      10 10 1 ADDI,  scan B,
   done LBL,
   9 G-PUSH
   10 G-PUSH ;

private
: C-PUSH-DATA-CELL ( n -- ) {: off :}
   9 XREG-RBASE off LDR,  9 G-PUSH ;

public
: C-PUSH-TRUST-SIG ( n n -- ) {: aoff uoff :}
   aoff C-PUSH-DATA-CELL
   uoff C-PUSH-DATA-CELL ;

: C-CALL-X11-SAVED ( -- )
   SP SP 16 SUBI,  30 SP 0 STR,
   11 BLR,
   30 SP 0 LDR,  SP SP 16 ADDI, ;

;package

package DECL-OWNER
public

: SKIP-SAME ( n label -- ) {: off:n same:label :}
   LBL {: different:label :}
   12 XREG-RBASE NCOMP-DISPATCH:DECL-CELL LDR,  12 different CBZ,
   12 12 off LDR,  11 12 CMP,  C-EQ same BCOND,
   different LBL, ;

;package

package DEF-TRUST

public

\ Resolve `trust-decl` into x11. A missing registrar names itself on fd 2 and
\ exits EXIT-STATUS:INTERNAL rather than publishing a definition whose effect nothing recorded.
\ Public because BDRAINPRETRUST needs the XT for its own push sequence.
: FIND ( -- )
   LBL LBL {: absent:label ready:label :}
   NCOMP-DISPATCH:DECL-EFFECT-OFF absent DECL-OWNER:TARGET
   ready A64ICODE:B,
   absent A64ICODE:LBL,  KWDATA:LKWTRUSTDECL KWDATA:TRUSTDECL$ STR:LEN ENGINE-EMIT:C-EXIT-LABEL
   ready A64ICODE:LBL, ;

;package

package LASTC-TRUST

\ Resolve `trust-raw`. A missing registrar names itself on fd 2 and exits EXIT-STATUS:INTERNAL.
: FIND-RAW ( -- )
   LBL LBL {: absent:label ready:label :}
   NCOMP-DISPATCH:DECL-RAW-OFF absent DECL-OWNER:TARGET
   ready A64ICODE:B,
   absent A64ICODE:LBL,  KWDATA:LKWTRUSTRAW KWDATA:TRUSTRAW$ STR:LEN ENGINE-EMIT:C-EXIT-LABEL
   ready A64ICODE:LBL, ;

public

: FIND-ACTIVE ( label -- ) {: absent:label :}
   LBL {: ready:label :}
   NCOMP-DISPATCH:DECL-RAW-OFF DECL-OWNER:FIND  11 ready CBNZ,
   9 XREG-RBASE HOOK-CELL LDR,  9 absent CBZ,
   FIND-RAW
   ready LBL, ;

: FIND-TARGET ( label -- ) {: absent:label :}
   11 XREG-RBASE NCOMP-DISPATCH:DECL-CELL LDR,  11 absent CBZ,
   NCOMP-DISPATCH:DECL-RAW-OFF absent DECL-OWNER:TARGET
   NCOMP-DISPATCH:DECL-RAW-OFF absent DECL-OWNER:SKIP-SAME ;

: PUBLISH ( -- )
   LBL {: nohook:label :}
   nohook FIND-ACTIVE
   C-PUSH-DREC-NAME
   CRSIG-A-CELL CRSIG-U-CELL C-PUSH-TRUST-SIG
   C-CALL-X11-SAVED
   nohook FIND-TARGET
   C-PUSH-DREC-NAME
   CRSIG-A-CELL CRSIG-U-CELL C-PUSH-TRUST-SIG
   C-CALL-X11-SAVED
   nohook LBL, ;

;package

package ENGINE-EMIT

public
\ x11 = the operation at OFF in the source owner's record. An owner whose record
\ ends before OFF (its byte size at [record-8]) or holds 0 there writes the line
\ text to fd 2 and exits EXIT-STATUS:INTERNAL.
: C-OWNER-FIELD ( n str -- ) {: off:n text:str :}
   A64ICODE:LBL A64ICODE:LBL A64ICODE:LBL {: absent:label msg:label ready:label :}
   11 XREG-RBASE NCOMP-DISPATCH:DECL-CELL A64ICODE:LDR,  11 absent A64ICODE:CBZ,
   10 11 8 A64ICODE:SUBI,  10 10 0 A64ICODE:LDR,
   10 off CELL + A64ICODE:CMPI,  A64ASM:C-LT absent A64ICODE:BCOND,
   11 11 off A64ICODE:LDR,  11 ready A64ICODE:CBNZ,
   absent A64ICODE:LBL,
      0 2 A64ICODE:MOVZ,  1 msg A64ICODE:ADR,  2 text STR:LEN A64ICODE:MOVZ,  SYSCALL:NR-WRITE SYSCALL:SYS,
      0 EXIT-STATUS:INTERNAL A64ICODE:MOVZ,  SYSCALL:OS-EXIT,
   msg text A64ICODE:DATA-AFTER
   ready A64ICODE:LBL, ;

\ After ndict++ the checker's rec-wide-publish consumes the RECW latch for this
\ definition's effect and, when wide, marks record ndict-1 DNAME-WIDE. The
\ call goes through the source owner's record, so the tail runs once checker.f
\ has stored it (DECL-CELL), not on the checking switch: a linker-built hb has
\ no HOOK-CELL, and its does> runtime publishes here. The engine prefix
\ self-load before checker.f has no owner.
: EM-REC-WIDE-PUBLISH ( -- )
   LBL {: nohook:label :}
   9 XREG-RBASE NCOMP-DISPATCH:DECL-CELL LDR,  9 nohook CBZ,
   NCOMP-DISPATCH:DECL-REC-WIDE-PUBLISH-OFF RECWPUB$ C-OWNER-FIELD
   C-CALL-X11-SAVED
   nohook LBL, ;

public

: C-RUNTIME-CRSIG-CLEAR ( -- )
   9 0 MOVZ,
   9 XREG-RBASE CRSIG-A-CELL STR,
   9 XREG-RBASE CRSIG-U-CELL STR, ;

;package

\ The does>-patch runtime routine emitter (LDOESPATCH): patches the created
\ word's RET into a branch and publishes the declared runtime effect. It clears
\ the created record's definer kind beside the patch: `create` stamped
\ DKIND:ADDR because its body pushed the data address, and a reader folding the
\ stale stamp would compile that address in place of a call. A zero clause entry
\ restores the bare body. A fresh created word keeps its RET and stamp; one an
\ earlier clause patched gets its RET back but keeps the cleared kind (LASTC may
\ name a constant, so the bare body is no evidence of a DATA push). The publish
\ tail is the colon tail: after LASTC-TRUST:PUBLISH, EM-REC-WIDE-PUBLISH drains
\ the checker's latch, so a wide clause effect marks the created record
\ (ndict-1, as `create` counted it) DNAME-WIDE.
package DOESPATCH

: NOTIFY-PUBLICATION ( -- )
   LBL {: done:label :}
   11 XREG-RBASE NCOMP-DISPATCH:DECL-CELL LDR,  11 done CBZ,
   12 11 CHECKER-OWNER-ABI:HEADER-BYTES SUBI,
   13 12 0 LDR,  14 CHECKER-OWNER-ABI:MAGIC LIT64,
   13 14 CMP,  C-NE done BCOND,
   13 12 8 LDR,
   14 CHECKER-OWNER-EXT:PUBLICATION-USE-OFF CELL + LIT64,
   13 14 CMP,  C-LT done BCOND,
   11 11 CHECKER-OWNER-EXT:PUBLICATION-USE-OFF LDR,  11 done CBZ,
   9 SP 24 LDR,  9 9 DBASE SUB,
   12 DREC MOVZ,  9 9 12 UDIV,
   9 G-PUSH  C-CALL-X11-SAVED
   done LBL, ;

\ Clear the kind of the patched record x11 and of every record that shares its
\ body. The body is a clause now, not a push or cell definer, so no record whose
\ code pointer [0] is that body may keep a stamp: an `EXPORT` alias copies its
\ target's code pointer and DKIND:VAL, and a stale VAL folds the alias into the
\ value it pushed when it was folded. An alias is made of an existing word, so
\ every one is newer than its target, and the scan walks only the records above
\ x11, in every wordlist. A record with no stamp has no alias with one, so it
\ scans nothing. Each match is rewritten through the alias. Clobbers x0, x5, x10
\ and x13-x15.
: CLEAR-KIND ( -- )
   LBL LBL LBL {: scan:label next:label done:label :}
   5 DKIND:MASK DNAME-CELL or -1 xor LIT64,
   13 11 16 LDR,  14 DKIND:MASK LIT64,  14 13 14 AND,
   13 13 5 AND,
   0 XREG-RBASE REGION-ALIAS:DELTA-CELL LDR,  0 11 0 ADD,  13 0 16 STR,
   14 done CBZ,
   13 11 0 LDR,                                          \ x13 = the patched body
   14 11 DREC ADDI,                                      \ x14 = the record above it
   15 XREG-RBASE NDICT-HW-CELL LDR,  15 NDICT CMP,  15 15 NDICT C-HI CSEL,
   10 DREC MOVZ,  15 15 10 MUL,  15 DBASE 15 ADD,       \ x15 = the end of every record ever published
   scan LBL,
   14 15 CMP,  C-CS done BCOND,
   10 14 0 LDR,  10 13 CMP,  C-NE next BCOND,
      0 XREG-RBASE REGION-ALIAS:DELTA-CELL LDR,  0 14 0 ADD,                \ x0 = the record through the alias
      10 14 16 LDR,  10 10 5 AND,  10 0 16 STR,
   next LBL,
   14 14 DREC ADDI,  scan B,
   done LBL, ;

public

\ Native defining words pass the measured clause entry and the made word's
\ facts text.
: PRIM ( -- )
   C G-POP  B G-POP  A G-POP
   B XREG-RBASE CRSIG-A-CELL STR,  C XREG-RBASE CRSIG-U-CELL STR,
   B A 0 ADDI,  LDOESPATCH LABEL@ BL, ;

private

: NONE-CLASS$ ( -- str )
   s" E-DOES-UNCREATED habu: " ;

: NONE$ ( -- str )
   s" does> has no created word" ;

\ A LASTC of zero names no record: none was created since boot, or the one it
\ named was retired by a motion that lowered NDICT. A LASTC whose wordlist cell
\ is WL:RETIRED names a record `undefine` retired in place, which leaves NDICT
\ alone. Either is rejected before anything is patched, recoverable inside
\ evaluate like the other definition errors.
: EMIT-NONE ( label -- ) {: have:label :}
   A64ICODE:LBL A64ICODE:LBL A64ICODE:LBL {: none:label class:label msg:label :}
   11 XREG-RBASE LASTC-CELL A64ICODE:LDR,  11 none A64ICODE:CBZ,
   12 11 40 A64ICODE:LDR,  13 WL:RETIRED invert A64ICODE:MOVN,  12 13 A64ICODE:CMP,  A64ASM:C-NE have A64ICODE:BCOND,
   none A64ICODE:LBL,
   0 2 A64ICODE:MOVZ,  1 class A64ICODE:ADR,  2 NONE-CLASS$ STR:LEN A64ICODE:MOVZ,  SYSCALL:NR-WRITE SYSCALL:SYS,
   ENGINE-EMIT:LPLACE A64ICODE:LABEL@ A64ICODE:BL,
   0 2 A64ICODE:MOVZ,  1 msg A64ICODE:ADR,  2 NONE$ STR:LEN A64ICODE:MOVZ,  SYSCALL:NR-WRITE SYSCALL:SYS,
   0 70 A64ICODE:MOVZ,  ENGINE-EMIT:LCOMPILEDIE A64ICODE:LABEL@ A64ICODE:B,
   class NONE-CLASS$ A64ICODE:DATA-AFTER  msg NONE$ A64ICODE:DATA-AFTER ;

public

: EMIT ( -- )
   LBL LBL LBL LBL LBL LBL
   {: nocr:label declared:label write:label flush:label
      have:label before:label :}
   LBL {: end:label :}
   s" (DOESPATCH)" LDOESPATCH LABEL@ LABEL>N end LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   LDOESPATCH LABEL@ LBL,
   have EMIT-NONE
   have LBL,
   RECORD-OPEN,  SP SP 32 SUBI,  10 SP 0 STR,
   11 XREG-RBASE LASTC-CELL LDR,                               \ created slot
   11 SP 24 STR,
   12 11 0 LDR,  13 11 8 LDR,
   13 13 4 SUBI,
   12 12 13 ADD,                                         \ the final RET/B slot
   12 SP 8 STR,
   9 12 0 ADDI,
   10 before CBNZ,
   14 12 0 LDRW,  5 W-RET LIT64,  14 5 CMP,  C-NE before BCOND,
   9 0 MOVZ,
   before LBL,
   9 SP 16 STR,
   10 11 0 ADDI,  EM-DEF-OCC:LBEFORE LABEL@ BL,
   10 SP 0 LDR,  9 SP 16 LDR,
   9 declared CBZ,
   10 SP 0 LDR,  12 SP 8 LDR,  11 XREG-RBASE LASTC-CELL LDR,
   14 W-RET LIT64,  10 write CBZ,                       \ an empty replacement cancels the previous clause
   14 10 12 SUB,  14 14 2 ASRI,                          \ delta words (negative)
   5 $3FFFFFF LIT64,  14 14 5 AND,
   5 $14000000 LIT64,  14 14 5 ORR,                      \ b D
   write LBL,
   13 XREG-RBASE REGION-ALIAS:DELTA-CELL LDR,  13 12 13 ADD,  14 13 0 STRW,
   10 flush CBZ,
   CLEAR-KIND
   flush LBL,
   12 SP 8 LDR,
   12 DCCVAU,  DSB-ISH,  12 ICIVAU,  DSB-ISH,  ISB,
   declared LBL,
   \ The patched body is now executable. Reissue its occurrence before the
   \ checker publishes the created word's contract through trust-raw.
   9 SP 16 LDR,  10 XREG-RBASE LASTC-CELL LDR,  EM-DEF-OCC:LAFTER LABEL@ BL,
   LBL {: noshadow:label :}
   11 XREG-RBASE NCOMP-DISPATCH:DOES-SHADOW-CELL LDR,  11 noshadow CBZ,
   9 XREG-RBASE LASTC-CELL LDR,  9 9 DBASE SUB,
   10 DREC MOVZ,  9 9 10 UDIV,  9 G-PUSH
   9 SP 0 LDR,  9 G-PUSH
   11 XREG-RBASE NCOMP-DISPATCH:DOES-SHADOW-CELL LDR,  C-CALL-X11-SAVED
   noshadow LBL,
   9 XREG-RBASE CRSIG-U-CELL LDR,  9 nocr CBZ,
      LASTC-TRUST:PUBLISH
      \ A second does> may replace an existing clause. Its new effect replaces
      \ the old wide mark, so a scalar result clears it.
      9 XREG-RBASE LASTC-CELL LDR,
      12 9 16 LDR,  10 DNAME-WIDE -1 xor LIT64,
      11 XREG-RBASE REGION-ALIAS:DELTA-CELL LDR,  11 9 11 ADD,              \ x11 = the record through the alias
      12 12 10 AND,  12 11 16 STR,
      EM-REC-WIDE-PUBLISH
      C-RUNTIME-CRSIG-CLEAR
   nocr LBL,
   \ The source observer sees the final effect.
   NOTIFY-PUBLICATION
   A64ICODE:SP A64ICODE:SP 32 A64ICODE:ADDI,  RT:RECORD-CLOSE,  A64ICODE:RET,
   end A64ICODE:LBL,  A64ICODE:DATA-AFTER, ;

;package

\ A record's name is stored once for every definer.
package DEFWRITE

public

\ The comparisons are unsigned and never wrap: a CP already at the ceiling, and
\ a length no region holds (a negative one among them), are rejected rather than
\ added. x12 = the length. Clobbers x11, x15 and the flags.
: NAME-ROOM ( label -- ) {: full:label :}
   LBL {: fits:label :}
   12 DNAME-INL CMPI,  C-LS fits BCOND,
   11 CODE-CEILING LIT64,  11 DBASE 11 ADD,
   CP 11 CMP,  C-CS full BCOND,                       \ CP is already at the ceiling
   11 11 CP SUB,                                      \ x11 = the room below it
   12 11 CMP,  C-CS full BCOND,                       \ the bytes alone reach it
   15 12 3 ADDI,  15 15 2 LSRI,  15 15 2 LSLI,
   15 11 CMP,  C-CS full BCOND,                       \ so do the padded bytes
   fits LBL, ;

\ Store record x9's name, x12 >= 1 bytes at x10, in room NAME-ROOM admitted.
\ Clobbers x10 x11 x13-x16.
: NAME-COPY ( -- )
   LBL LBL LBL LBL LBL LBL {: short lcopy lcd scopy scd done :}
   11 XREG-RBASE REGION-ALIAS:DELTA-CELL LDR,  11 9 11 ADD,
   14 0 MOVZ,  14 11 24 STR,  14 11 32 STR,           \ canonical name/padding before either form
   13 12 0 ADDI,
   12 DNAME-INL CMPI,  C-LS short BCOND,
      14 DNAME-EXT LIT64,  13 13 14 ORR,  13 11 16 STR,
      15 12 3 ADDI,  15 15 2 LSRI,  15 15 2 LSLI,
      16 CP 15 ADD,
      CP 11 24 STR,
      11 XREG-RBASE REGION-ALIAS:DELTA-CELL LDR,  11 CP 11 ADD,
      14 12 0 ADDI,
      lcopy LBL,  14 lcd CBZ,
         15 10 0 LDRB,  15 11 0 STRB,
         10 10 1 ADDI,  11 11 1 ADDI,  14 14 1 SUBI,  lcopy B,
      lcd LBL,
      CP 16 0 ADDI,
      done B,
   short LBL,
      13 11 16 STR,
      11 11 24 ADDI,  14 12 0 ADDI,
      scopy LBL,  14 scd CBZ,
         15 10 0 LDRB,  15 11 0 STRB,
         10 10 1 ADDI,  11 11 1 ADDI,  14 14 1 SUBI,  scopy B,
      scd LBL,
   done LBL, ;

;package

package DOES-REC

\ SUF-LEN and COPY-NAME's five byte stores spell src/core/does-clause.f
\ DOES-CLAUSE:SUFFIX$; this emitter runs before that word exists, so the two
\ change together.
5 constant SUF-LEN                                     \ ";does"

public

\ x11 = the parent's pending record, x13 = the clause name's length, x14 = the
\ parent's name bytes, x15 = the clause name's length rounded up to a word.
: NAME$ ( -- )
   LBL {: inl:label :}
   11 XREG-RBASE PEND-CELL LDR,
   12 11 16 LDR,
   13 12 0 ADDI,  13 13 DNAME-FLAG-BITS LSLI,  13 13 DNAME-FLAG-BITS LSRI,       \ the parent's own name length
   14 11 24 ADDI,
   12 12 DNAME-EXT ANDI,  12 inl CBZ,
      14 11 24 LDR,                                    \ ... which is a pointer when it is long
   inl LBL,
   13 13 SUF-LEN ADDI,
   15 13 3 ADDI,  15 15 2 LSRI,  15 15 2 LSLI, ;

\ Copy the derived name to x10, padded to x15 bytes. NAME$ has already supplied
\ x11..x15 and the caller owns the padded span.
: COPY-NAME ( -- )
   LBL LBL LBL LBL {: cpy:label cpd:label pad:label pend:label :}
   12 13 SUF-LEN SUBI,
   cpy LBL,  12 cpd CBZ,
      9 14 0 LDRB,  9 10 0 STRB,
      14 14 1 ADDI,  10 10 1 ADDI,  12 12 1 SUBI,  cpy B,
   cpd LBL,
   9 $3B MOVZ,  9 10 0 STRB,  10 10 1 ADDI,            \ ';'
   9 $64 MOVZ,  9 10 0 STRB,  10 10 1 ADDI,            \ 'd'
   9 $6F MOVZ,  9 10 0 STRB,  10 10 1 ADDI,            \ 'o'
   9 $65 MOVZ,  9 10 0 STRB,  10 10 1 ADDI,            \ 'e'
   9 $73 MOVZ,  9 10 0 STRB,  10 10 1 ADDI,            \ 's'
   12 15 13 SUB,  9 0 MOVZ,
   pad LBL,  12 pend CBZ,
      9 10 0 STRB,  10 10 1 ADDI,  12 12 1 SUBI,  pad B,
   pend LBL, ;

\ Write the clause record in the existing pending+1 slot; entry and len name
\ the registers that hold the clause entry and its recorded body length.
: RECORD ( n n -- )
   {: entry:n len:n :}
   14 NDICT 1 ADDI,  9 DREC MOVZ,  14 14 9 MUL,  14 DBASE 14 ADD,
   9 XREG-RBASE REGION-ALIAS:DELTA-CELL LDR,  14 14 9 ADD,
   9 0 MOVZ,                                           \ a slot an abandoned definition may have written
   9 14 0 STR,  9 14 8 STR,  9 14 16 STR,
   9 14 24 STR,  9 14 32 STR,  9 14 40 STR,
   entry 14 0 STR,                                     \ [0] = the clause entry
   len 14 8 STR,                                       \ [8] = its recorded body length
   9 DNAME-EXT LIT64,  9 13 9 ORR,  9 14 16 STR,       \ [16] = its name length, out of line
   9 CP 0 ADDI,  9 14 24 STR,                          \ [24] = the name bytes
   11 XREG-RBASE PEND-CELL LDR,  9 11 40 LDR,  9 14 40 STR, ; \ [40] = the parent's wordlist

\ Native publication has already emitted the clause. Append only the permanent
\ derived name and record, using the measured entry and length it supplies.
: NATIVE-PRIM ( -- )
   B G-POP  A G-POP
   5 A 0 ADDI,  6 B 0 ADDI,
   NAME$
   10 XREG-RBASE REGION-ALIAS:DELTA-CELL LDR,  10 CP 10 ADD,  COPY-NAME
   5 6 RECORD
   9 1 MOVZ,  9 XREG-RBASE CLAUSE-CELL STR,                  \ an imported definer had no `does>`
   CP CP 15 ADD, ;

;package

package ENGINE-EMIT
public
: C-CLEAR-TRUSTED-STATE ( -- )
   9 0 MOVZ,
   9 XREG-RBASE NCOMP-DISPATCH:COMP-LATCH-CELL STR,
   9 XREG-RBASE TSIG-A-CELL STR,   9 XREG-RBASE TSIG-U-CELL STR,
   9 XREG-RBASE TCSIG-A-CELL STR,  9 XREG-RBASE TCSIG-U-CELL STR,
   9 XREG-RBASE DOESB-CELL STR,  9 XREG-RBASE CLAUSE-CELL STR,
   9 XREG-RBASE TRUSTED-CELL STR, ;

;package

\ The bodies of the definition and replay writers: each checks before it writes
\ a record, so no reader sees a half-written one. FPRIM frames x30 around each.
package DEFWRITE

\ The rejection at the label: the text and the primitive's lr, which BLs in the
\ body replace and the frame keeps.
: REJECT-AT ( str label n -- ) {: text:str at:label rc:n :}
   at A64ICODE:LBL,  CRASH:CALLER-LR,  text rc CRASH:DIE-LINE, ;

\ x<dst> = the address of record x<ix>; dst and ix differ.
: REC-AT, ( n n -- ) {: dst:n ix:n :}
   dst DREC MOVZ,  dst ix dst MUL,  dst DBASE dst ADD, ;

\ A pending definition's record is slot NDICT, the slot a record writer fills.
: NOT-PENDING, ( label -- ) {: bad:label :}
   9 XREG-RBASE PEND-CELL LDR,  9 bad CBNZ, ;

\ Slot DICT-CAP is the control-flow band, not a record.
: DICT-ROOM, ( label -- ) {: bad:label :}
   9 DICT-CAP LIT64,  NDICT 9 CMP,  C-CS bad BCOND, ;

\ An empty name, and one whose copy would reach the code ceiling. x1 = the
\ length; x12 takes a copy for NAME-ROOM.
: NAME-SIZE, ( label -- ) {: bad:label :}
   1 bad CBZ,
   12 1 0 ADDI,  bad NAME-ROOM ;

\ A live record for the name x0/x1 in wordlist x2. WLFIND keeps x0, x1,
\ x2 and x13, and clobbers x3-x12 and x14-x17.
: FRESH, ( label -- ) {: bad:label :}
   WLFIND:LENTRY LABEL@ BL,  12 bad CBNZ, ;

\ Wid x2 is one of wl.f's WL markers, not a wordlist: every wordlist id
\ is at least 0.
: REAL-WID, ( label -- ) {: bad:label :}
   2 0 CMPI,  C-LT bad BCOND, ;

\ After the seal, wid x2 is protected when it is an OWNER-API wordlist.
: OPEN-WID, ( label -- ) {: prot:label :}
   LBL {: open:label :}
   9 XREG-RBASE SEAL-NDICT-CELL LDR,  9 open CBZ,
   2 OWNER-API-PUB-WID CMPI,  C-EQ prot BCOND,
   2 OWNER-API-PRI-WID CMPI,  C-EQ prot BCOND,
   open LBL, ;

\ Count record NDICT and index it.
: PUBLISH, ( -- )
   EM-DEF-OCC:LAPPEND LABEL@ BL,  LHIDXADD LABEL@ BL, ;

\ x<r> = the replay scope band; its cells are reached as offsets from that base.
: BAND, ( n -- ) {: r:n :}
   r REPLAY-SCOPE:LATCH LIT64,  r XREG-RBASE r ADD, ;

: BAND-OFF ( n -- n ) REPLAY-SCOPE:LATCH - ;

\ While an overlay is open, raise its high-water mark to NDICT: the records the
\ overlay published are [the saved NDICT, HW). Clobbers x8 and x14.
: HW-RAISE, ( -- )
   LBL {: keep:label :}
   8 BAND,
   14 8 REPLAY-SCOPE:LATCH BAND-OFF LDR,  14 keep CBZ,
   14 8 REPLAY-SCOPE:HW BAND-OFF LDR,  NDICT 14 CMP,  C-LS keep BCOND,
   NDICT 8 REPLAY-SCOPE:HW BAND-OFF STR,
   keep LBL, ;

\ One scope cell, at off from x<base>, into band cell `cell` at x8 when save is
\ true and back out of it when it is false. Clobbers x14.
: SAVED, ( n n n bool -- ) {: base:n off:n cell:n save:bool :}
   save if
      14 base off LDR,  14 8 cell BAND-OFF STR,
   else
      14 8 cell BAND-OFF LDR,  14 base off STR,
   then ;

\ The scope replay-open saves and replay-close restores, beside NDICT and CP.
\ x8 = the band. Clobbers x10 and x14.
: SCOPE, ( bool -- ) {: save:bool :}
   XREG-RBASE WIDN-CELL REPLAY-SCOPE:WIDN save SAVED,
   XREG-RBASE CUR-CELL REPLAY-SCOPE:CUR save SAVED,
   XREG-RBASE PKG-PUB-CELL REPLAY-SCOPE:PKG-PUB save SAVED,
   XREG-RBASE PKG-PRI-CELL REPLAY-SCOPE:PKG-PRI save SAVED,
   XREG-RBASE PKG-PARENT-CELL REPLAY-SCOPE:PKG-PARENT save SAVED,
   XREG-RBASE PKG-REC-CELL REPLAY-SCOPE:PKG-REC save SAVED,
   ENCLOSING:END ENCLOSING:PUB - 0 do
      XREG-RBASE ENCLOSING:PUB i +  REPLAY-SCOPE:ENCLOSING i +  save SAVED,
   CELL +loop
   10 USE-BAND-OFF LIT64,  10 XREG-RBASE 10 ADD,
   10 USE-DEPTH-CELL USE-BAND-OFF - REPLAY-SCOPE:USE-DEPTH save SAVED,
   10 USE-PKG-SAVE-CELL USE-BAND-OFF - REPLAY-SCOPE:USE-PKG-SAVE save SAVED,
   USE-MAX 0 ?do
      10 USE-WIDS-OFF USE-BAND-OFF - i cells +  REPLAY-SCOPE:USE-WIDS i cells +  save SAVED,
   loop ;

\ Zero the cells [x10, x11). Clobbers x10 and x15.
: ZERO-SPAN, ( -- )
   LBL LBL {: next:label done:label :}
   15 0 MOVZ,
   next LBL,  10 11 CMP,  C-CS done BCOND,
      15 10 0 STR,  10 10 8 ADDI,  next B,
   done LBL, ;

public

\ The entry of every replay record: executing one is an error the record has no
\ code to report.
variable LREPLAYTRAP

: EMIT-REPLAY-TRAP ( -- )
   A64ICODE:LBL {: end:label :}
   s" (REPLAY-TRAP)" LREPLAYTRAP A64ICODE:LABEL@ LABEL>N end LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   LREPLAYTRAP A64ICODE:LABEL@ A64ICODE:LBL,
   s" E-REPLAY-RECORD habu: replay record executed" EXIT-STATUS:INTERNAL CRASH:DIE-LINE,
   end A64ICODE:LBL,  A64ICODE:DATA-AFTER, ;

\ namespace-record ( ^u8 n bool -- n )
\ A name holds at most one colon, never at an edge: a part's path `A:B`.
: NAMESPACE-RECORD ( -- )
   LBL LBL LBL LBL LBL LBL {: bad scan next clean nopri done :}
   s" E-TASK-COMPILE" s" namespace-record" B-TASK-GUARD
   13 G-POP  1 G-POP  0 G-POP                         \ x13 = the flag, x1 = the length, x0 = the name
   bad NOT-PENDING,
   bad DICT-ROOM,
   bad NAME-SIZE,
   14 0 MOVZ,  16 0 MOVZ,                             \ x16 = a colon seen
   scan LBL,  14 1 CMP,  C-CS clean BCOND,
      15 0 14 ADD,  15 15 0 LDRB,  15 $3A CMPI,  C-NE next BCOND,
         16 bad CBNZ,  14 bad CBZ,
         15 14 1 ADDI,  15 1 CMP,  C-CS bad BCOND,
         16 1 MOVZ,
   next LBL,  14 14 1 ADDI,  scan B,
   clean LBL,
   2 XREG-RBASE BOOT:NAMESPACE-WL-CELL LDR,
   bad FRESH,
   10 0 0 ADDI,  12 1 0 ADDI,  3 13 0 ADDI,           \ the name, the flag
   9 NDICT REC-AT,
   NAME-COPY
   11 XREG-RBASE REGION-ALIAS:DELTA-CELL LDR,  11 9 11 ADD,
   14 XREG-RBASE WIDN-CELL LDR,  14 11 0 STR,                \ [0] = a fresh wid
   14 14 1 ADDI,  15 0 MOVZ,
   3 nopri CBZ,
      15 14 0 ADDI,  14 14 1 ADDI,                    \ [8] = a second one
   nopri LBL,
   15 11 8 STR,  14 XREG-RBASE WIDN-CELL STR,
   15 XREG-RBASE BOOT:NAMESPACE-WL-CELL LDR,  15 11 40 STR,
   PUBLISH,
   HW-RAISE,                                          \ an overlay's record dies at replay-close
   9 NDICT 1 SUBI,  9 G-PUSH
   done B,
   s" E-SEAL-VIOLATION habu: namespace-record with a definition pending, no record room, an empty name or one reaching the code ceiling, a colon at an edge or twice, or a name already recorded"
   bad EXIT-STATUS:SEAL-VIOLATION REJECT-AT
   done LBL, ;

\ namespace-private ( n -- )
: NAMESPACE-PRIVATE ( -- )
   LBL LBL {: bad done :}
   s" E-TASK-COMPILE" s" namespace-private" B-TASK-GUARD
   OVERLAY-EMIT:GUARD,
   0 G-POP
   0 NDICT CMP,  C-CS bad BCOND,
   9 0 REC-AT,
   14 9 40 LDR,  14 0 CMPI,  C-GE bad BCOND,             \ a live package record
   15 WL:RETIRED invert MOVN,  14 15 CMP,  C-EQ bad BCOND,
   15 WL:RETIRED-NAMESPACE invert MOVN,  14 15 CMP,  C-EQ bad BCOND,
   14 9 8 LDR,  14 bad CBNZ,
   11 XREG-RBASE REGION-ALIAS:DELTA-CELL LDR,  11 9 11 ADD,
   14 XREG-RBASE WIDN-CELL LDR,  14 11 8 STR,
   14 14 1 ADDI,  14 XREG-RBASE WIDN-CELL STR,
   14 XREG-RBASE DICT-CHANGES-CELL LDR,  14 14 1 ADDI,  14 XREG-RBASE DICT-CHANGES-CELL STR,
   done B,
   s" E-SEAL-VIOLATION habu: namespace-private index not a live package record below NDICT, or a record that has a private wordlist"
   bad EXIT-STATUS:SEAL-VIOLATION REJECT-AT
   done LBL, ;

\ alias-record ( ^u8 n n n -- ) name, source index, wid
: ALIAS-RECORD ( -- )
   LBL LBL LBL LBL {: bad prot notval done :}
   s" E-TASK-COMPILE" s" alias-record" B-TASK-GUARD
   OVERLAY-EMIT:GUARD,
   2 G-POP  4 G-POP  1 G-POP  0 G-POP                 \ x2 = the wid, x4 = the source, x1/x0 = the name
   bad REAL-WID,
   prot OPEN-WID,
   bad NOT-PENDING,
   4 NDICT CMP,  C-CS bad BCOND,
   5 4 REC-AT,
   14 5 40 LDR,  14 0 CMPI,  C-LT bad BCOND,           \ a package record or a retired one has no live body
   14 5 16 LDR,  14 14 DNAME-INT ANDI,  14 bad CBNZ,  \ an internal body: the alias would drop its gate
   bad DICT-ROOM,
   bad NAME-SIZE,
   13 4 0 ADDI,
   bad FRESH,
   3 2 0 ADDI,  4 13 0 ADDI,  10 0 0 ADDI,  12 1 0 ADDI,
   9 NDICT REC-AT,
   NAME-COPY
   11 XREG-RBASE REGION-ALIAS:DELTA-CELL LDR,  11 9 11 ADD,
   5 4 REC-AT,
   14 5 0 LDR,  14 11 0 STR,                           \ [0] = the source's entry
   14 5 8 LDR,  14 11 8 STR,                           \ [8] = its recorded length
   16 5 16 LDR,
   15 DNAME-IMM DNAME-WIDE or DNAME-TARGET or DNAME-COPY or DNAME-UNITS or LIT64,  14 16 15 AND,
   15 DKIND:MASK LIT64,  16 16 15 AND,
   15 DKIND:VAL LIT64,  16 15 CMP,  C-NE notval BCOND,
      14 14 15 ORR,                                    \ only an immutable value keeps its fixed kind
   notval LBL,
   15 9 16 LDR,  15 15 14 ORR,  15 11 16 STR,
   3 11 40 STR,
   PUBLISH,
   done B,
   s" E-SEAL-VIOLATION habu: alias-record with a marker wid, a definition pending, a source that is no live definition or is internal, no record room, an empty name or one reaching the code ceiling, or a name taken"
   bad EXIT-STATUS:SEAL-VIOLATION REJECT-AT
   s" E-SEAL-WORDLIST habu: alias-record into a wordlist protected by the seal"
   prot EXIT-STATUS:SEAL-WORDLIST REJECT-AT
   done LBL, ;

\ package-scope! ( n n -- )
: PACKAGE-SCOPE ( -- )
   LBL LBL LBL LBL LBL LBL LBL LBL {: bad set inline scan part top store done :}
   1 G-POP  0 G-POP                                   \ x1 = the parent wid, x0 = the record
   15 0 MOVN,  0 15 CMP,  C-NE set BCOND,
      1 bad CBNZ,                                     \ only `-1 0` clears
      9 0 MOVZ,
      9 XREG-RBASE PKG-PUB-CELL STR,  9 XREG-RBASE PKG-PRI-CELL STR,
      9 XREG-RBASE PKG-PARENT-CELL STR,  9 XREG-RBASE PKG-REC-CELL STR,
      9 XREG-RBASE ENCLOSING:PUB STR,  9 XREG-RBASE ENCLOSING:PRI STR,
      9 XREG-RBASE ENCLOSING:PARENT STR,  9 XREG-RBASE ENCLOSING:REC STR,
      done B,
   set LBL,
   0 NDICT CMP,  C-CS bad BCOND,
   9 0 REC-AT,
   14 9 40 LDR,  14 0 CMPI,  C-GE bad BCOND,             \ a live package record
   15 WL:RETIRED invert MOVN,  14 15 CMP,  C-EQ bad BCOND,
   15 WL:RETIRED-NAMESPACE invert MOVN,  14 15 CMP,  C-EQ bad BCOND,
   12 9 8 LDR,  12 bad CBZ,
   2 9 16 LDR,  2 2 DNAME-FLAG-BITS LSLI,  2 2 DNAME-FLAG-BITS LSRI,   \ x2 = the name's length
   4 9 24 ADDI,
   14 9 16 LDR,  14 14 DNAME-EXT ANDI,  14 inline CBZ,
      4 9 24 LDR,                                     \ x4 = the name's bytes
   inline LBL,
   3 0 MOVZ,
   scan LBL,  3 2 CMP,  C-CS top BCOND,
      15 4 3 ADD,  15 15 0 LDRB,  15 $3A CMPI,  C-EQ part BCOND,
      3 3 1 ADDI,  scan B,
   part LBL,
      14 XREG-RBASE PKG-PUB-CELL LDR,  14 bad CBZ,          \ no package open
      14 XREG-RBASE ENCLOSING:PUB LDR,  14 bad CBNZ,        \ a part is open
      14 XREG-RBASE PKG-PUB-CELL LDR,  14 XREG-RBASE ENCLOSING:PUB STR,
      14 XREG-RBASE PKG-PRI-CELL LDR,  14 XREG-RBASE ENCLOSING:PRI STR,
      14 XREG-RBASE PKG-PARENT-CELL LDR,  14 XREG-RBASE ENCLOSING:PARENT STR,
      14 XREG-RBASE PKG-REC-CELL LDR,  14 XREG-RBASE ENCLOSING:REC STR,
      store B,
   top LBL,
      14 0 MOVZ,
      14 XREG-RBASE ENCLOSING:PUB STR,  14 XREG-RBASE ENCLOSING:PRI STR,
      14 XREG-RBASE ENCLOSING:PARENT STR,  14 XREG-RBASE ENCLOSING:REC STR,
   store LBL,
   11 9 0 LDR,
   11 XREG-RBASE PKG-PUB-CELL STR,  12 XREG-RBASE PKG-PRI-CELL STR,
   1 XREG-RBASE PKG-PARENT-CELL STR,  9 XREG-RBASE PKG-REC-CELL STR,
   done B,
   s" E-SEAL-VIOLATION habu: package-scope! index not a live package record below NDICT with a private wordlist, a part outside a package or inside a part, or -1 with a parent"
   bad EXIT-STATUS:SEAL-VIOLATION REJECT-AT
   done LBL, ;

\ replay-open ( -- )
: REPLAY-OPEN ( -- )
   LBL LBL LBL {: bad none done :}
   s" E-TASK-COMPILE" s" replay-open" B-TASK-GUARD
   8 BAND,
   14 8 REPLAY-SCOPE:LATCH BAND-OFF LDR,  14 bad CBNZ,   \ an overlay is open
   9 XREG-RBASE PEND-CELL LDR,  9 none CBZ,
      14 XREG-RBASE TASKS-LIVE-CELL LDR,  14 bad CBNZ,
      10 NDICT REC-AT,
      DREC 0 do  14 10 i LDR,  14 XREG-RBASE REPLAY-SCOPE:PEND-REC i + STR,  CELL +loop
      9 XREG-RBASE REPLAY-SCOPE:PEND STR,
      14 0 MOVZ,  14 XREG-RBASE PEND-CELL STR,
   none LBL,
   NDICT 8 REPLAY-SCOPE:NDICT BAND-OFF STR,
   CP 8 REPLAY-SCOPE:CP BAND-OFF STR,
   0 0= SCOPE,
   NDICT 8 REPLAY-SCOPE:HW BAND-OFF STR,
   14 1 MOVZ,  14 8 REPLAY-SCOPE:LATCH BAND-OFF STR,
   done B,
   s" E-SEAL-VIOLATION habu: replay-open with an overlay open, or a definition pending while a task is live"
   bad EXIT-STATUS:SEAL-VIOLATION REJECT-AT
   done LBL, ;

\ replay-record ( ^u8 n n -- ) name, wid: a codeless record, whose entry
\ is the trap. It needs no OPEN-WID: it can only trap, and replay-close
\ removes it.
: REPLAY-RECORD ( -- )
   LBL LBL {: bad done :}
   s" E-TASK-COMPILE" s" replay-record" B-TASK-GUARD
   2 G-POP  1 G-POP  0 G-POP                          \ x2 = the wid, x1/x0 = the name
   bad REAL-WID,
   8 BAND,
   14 8 REPLAY-SCOPE:LATCH BAND-OFF LDR,  14 bad CBZ,   \ no overlay
   bad NOT-PENDING,
   bad DICT-ROOM,
   bad NAME-SIZE,
   bad FRESH,
   3 2 0 ADDI,  10 0 0 ADDI,  12 1 0 ADDI,
   9 NDICT REC-AT,
   NAME-COPY
   11 XREG-RBASE REGION-ALIAS:DELTA-CELL LDR,  11 9 11 ADD,
   14 LREPLAYTRAP LABEL@ ADR,  14 11 0 STR,            \ [0] = the trap
   14 0 MOVZ,  14 11 8 STR,
   3 11 40 STR,
   PUBLISH,
   HW-RAISE,
   done B,
   s" E-SEAL-VIOLATION habu: replay-record with a marker wid, no overlay, a definition pending, no record room, an empty name or one reaching the code ceiling, or a name taken"
   bad EXIT-STATUS:SEAL-VIOLATION REJECT-AT
   done LBL, ;

\ record-wid! ( n n -- ) wid, index: the overlay retires a record with wid -2
\ and later gives it back the wid it logged, in reverse order. The wid cell is
\ half the record's hash key, and a compaction between the two re-keys the
\ retired record on RETIRED's chain, so after each store the record is indexed
\ under the wid it now holds.
\ Between a restore and replay-close one wordlist can hold two live records of
\ one name, the restored record and a replay record, and the hash probe and
\ the wordlist scan may answer with different ones. The owner ends every such
\ window before any lookup: CLOSE's restore with replay-close, a frame
\ ROLLBACK's with the ndict! that drops the replay record.
: RECORD-WID ( -- )
   LBL LBL LBL LBL {: bad wid store done :}
   s" E-TASK-COMPILE" s" record-wid!" B-TASK-GUARD
   3 G-POP  13 G-POP                                  \ x3 = the index, x13 = the wid
   8 BAND,
   14 8 REPLAY-SCOPE:LATCH BAND-OFF LDR,  14 bad CBZ,   \ no overlay
   3 NDICT CMP,  C-CS bad BCOND,
   9 3 REC-AT,
   14 9 40 LDR,  14 0 CMPI,  C-GE wid BCOND,             \ a wordlist
   15 WL:RETIRED invert MOVN,  14 15 CMP,  C-EQ wid BCOND,
   15 WL:RETIRED-NAMESPACE invert MOVN,  14 15 CMP,  C-NE bad BCOND,
   wid LBL,
   13 0 CMPI,  C-GE store BCOND,                         \ a wordlist
   15 WL:RETIRED invert MOVN,  13 15 CMP,  C-EQ store BCOND,
   15 WL:RETIRED-NAMESPACE invert MOVN,  13 15 CMP,  C-NE bad BCOND,
   store LBL,
   14 XREG-RBASE REGION-ALIAS:DELTA-CELL LDR,  14 9 14 ADD,  13 14 40 STR,
   HIDX-EMIT:LREKEY LABEL@ BL,
   done B,
   s" E-SEAL-VIOLATION habu: record-wid! with no overlay, an index at or past NDICT, or an old or new wid neither a wordlist nor a retired marker"
   bad EXIT-STATUS:SEAL-VIOLATION REJECT-AT
   done LBL, ;

\ record-rekey ( n -- ) index, below NDICT: the body checks nothing.
: RECORD-REKEY ( -- )
   3 G-POP  HIDX-EMIT:LREKEY LABEL@ BL, ;

\ replay-private ( n bool -- ) namespace index, flag: true gives the record a
\ fresh private wid, as `package` gives one to a record a qualified definition
\ made; false takes back the one it gave. replay-close puts WIDN back but
\ nothing of a record below the saved NDICT, so the owner logs each grant and
\ takes it back before the close.
: REPLAY-PRIVATE ( -- )
   LBL LBL LBL {: bad give done :}
   s" E-TASK-COMPILE" s" replay-private" B-TASK-GUARD
   13 G-POP  3 G-POP                                  \ x13 = the flag, x3 = the index
   8 BAND,
   14 8 REPLAY-SCOPE:LATCH BAND-OFF LDR,  14 bad CBZ,   \ no overlay
   3 NDICT CMP,  C-CS bad BCOND,
   9 3 REC-AT,
   14 9 40 LDR,  14 0 CMPI,  C-GE bad BCOND,             \ a live package record
   15 WL:RETIRED invert MOVN,  14 15 CMP,  C-EQ bad BCOND,
   15 WL:RETIRED-NAMESPACE invert MOVN,  14 15 CMP,  C-EQ bad BCOND,
   15 XREG-RBASE DICT-CHANGES-CELL LDR,  15 15 1 ADDI,  15 XREG-RBASE DICT-CHANGES-CELL STR,
   14 9 8 LDR,
   13 give CBNZ,
      15 8 REPLAY-SCOPE:WIDN BAND-OFF LDR,  14 15 CMP,  C-CC bad BCOND,
      15 XREG-RBASE REGION-ALIAS:DELTA-CELL LDR,  15 9 15 ADD,
      14 0 MOVZ,  14 15 8 STR,
      done B,
   give LBL,
   14 bad CBNZ,
   15 XREG-RBASE REGION-ALIAS:DELTA-CELL LDR,  15 9 15 ADD,
   14 XREG-RBASE WIDN-CELL LDR,  14 15 8 STR,
   14 14 1 ADDI,  14 XREG-RBASE WIDN-CELL STR,
   done B,
   s" E-SEAL-VIOLATION habu: replay-private with no overlay, an index not a live package record below NDICT, a grant to a record that has one, or a take-back below the saved WIDN"
   bad EXIT-STATUS:SEAL-VIOLATION REJECT-AT
   done LBL, ;

\ replay-close ( -- ): every check comes before the first store, and the parked
\ definition goes back into slot NDICT last, after the records [NDICT, HW) are
\ zeroed. Engine writers only raise WIDN past the saved count, so the WIDN
\ rejection meets a raw store to WIDN-CELL, which nothing else rejects.
: REPLAY-CLOSE ( -- )
   LBL LBL LBL {: bad unparked done :}
   s" E-TASK-COMPILE" s" replay-close" B-TASK-GUARD
   8 BAND,
   14 8 REPLAY-SCOPE:LATCH BAND-OFF LDR,  14 bad CBZ,   \ no overlay
   bad NOT-PENDING,
   4 8 REPLAY-SCOPE:NDICT BAND-OFF LDR,  NDICT 4 CMP,  C-CC bad BCOND,
   5 8 REPLAY-SCOPE:HW BAND-OFF LDR,  NDICT 5 CMP,  C-HI bad BCOND,
   6 8 REPLAY-SCOPE:CP BAND-OFF LDR,  CP 6 CMP,  C-CC bad BCOND,
   14 8 REPLAY-SCOPE:WIDN BAND-OFF LDR,  15 XREG-RBASE WIDN-CELL LDR,
   15 14 CMP,  C-CC bad BCOND,
   14 XREG-RBASE REPLAY-SCOPE:PEND LDR,  14 unparked CBZ,
   14 XREG-RBASE TASKS-LIVE-CELL LDR,  14 bad CBNZ,
   unparked LBL,
   10 DREC MOVZ,  11 5 10 MUL,  10 NDICT 10 MUL,
   10 DBASE 10 ADD,  11 DBASE 11 ADD,                 \ records [x10, x11)
   12 XREG-RBASE REGION-ALIAS:DELTA-CELL LDR,  10 10 12 ADD,  11 11 12 ADD,
   ZERO-SPAN,
   8 BAND,
   0 0<> SCOPE,
   10 8 0 ADDI,  11 8 REPLAY-SCOPE:END BAND-OFF ADDI,
   ZERO-SPAN,
   10 8 REPLAY-SCOPE:ENCLOSING BAND-OFF ADDI,
   11 10 ENCLOSING:END ENCLOSING:PUB - ADDI,
   ZERO-SPAN,
   14 XREG-RBASE REPLAY-SCOPE:PEND LDR,  14 done CBZ,
   9 NDICT REC-AT,
   11 XREG-RBASE REGION-ALIAS:DELTA-CELL LDR,  11 9 11 ADD,
   DREC 0 do  14 XREG-RBASE REPLAY-SCOPE:PEND-REC i + LDR,  14 11 i STR,  CELL +loop
   9 XREG-RBASE PEND-CELL STR,
   14 0 MOVZ,  14 XREG-RBASE REPLAY-SCOPE:PEND STR,
   DREC 0 do  14 XREG-RBASE REPLAY-SCOPE:PEND-REC i + STR,  CELL +loop
   done B,
   s" E-SEAL-VIOLATION habu: replay-close with no overlay, a definition pending, a parked definition while a task is live, NDICT below the saved count or above HW, CP below the saved CP, or WIDN below the saved WIDN"
   bad EXIT-STATUS:SEAL-VIOLATION REJECT-AT
   done LBL, ;

\ replay-widn! ( n -- ): put WIDN back to N, a mark the owner read while the
\ overlay was open, as a rollback inside the overlay drops what it made since
\ the mark. The records ndict! drops and the private wids replay-private takes
\ back held every wid at or above N, so none is handed out twice. It rejects no
\ overlay, N below the saved WIDN, which would hand out again a wid from before
\ the overlay, and N above WIDN, both compared unsigned. A mark is never below
\ the saved WIDN, so replay-close's WIDN check keeps holding.
: REPLAY-WIDN ( -- )
   LBL LBL {: bad done :}
   s" E-TASK-COMPILE" s" replay-widn!" B-TASK-GUARD
   13 G-POP                                           \ x13 = the mark
   8 BAND,
   14 8 REPLAY-SCOPE:LATCH BAND-OFF LDR,  14 bad CBZ,   \ no overlay
   14 8 REPLAY-SCOPE:WIDN BAND-OFF LDR,  13 14 CMP,  C-CC bad BCOND,
   15 XREG-RBASE WIDN-CELL LDR,  13 15 CMP,  C-HI bad BCOND,
   13 XREG-RBASE WIDN-CELL STR,
   done B,
   s" E-SEAL-VIOLATION habu: replay-widn! with no overlay, or a mark below the saved WIDN or above WIDN"
   bad EXIT-STATUS:SEAL-VIOLATION REJECT-AT
   done LBL, ;

\ def-open ( ^u8 n n n -- ) name, wid, kind
: DEF-OPEN ( -- )
   LBL LBL LBL {: bad prot done :}
   s" E-TASK-COMPILE" s" def-open" B-TASK-GUARD
   OVERLAY-EMIT:GUARD,
   4 G-POP  2 G-POP  1 G-POP  0 G-POP                 \ x4 = the kind, x2 = the wid, x1/x0 = the name
   14 DKIND:MASK DNAME-CELL or DNAME-ALLOC or DNAME-BUFFER or DNAME-TARGET or invert LIT64,  14 4 14 AND,  14 bad CBNZ,
   bad REAL-WID,
   prot OPEN-WID,
   bad NOT-PENDING,
   9 CODE-CEILING LIT64,  9 DBASE 9 ADD,  CP 9 CMP,  C-CS bad BCOND,
   bad DICT-ROOM,
   bad NAME-SIZE,
   13 4 0 ADDI,
   bad FRESH,
   3 2 0 ADDI,  4 13 0 ADDI,  10 0 0 ADDI,  12 1 0 ADDI,
   9 NDICT REC-AT,
   NAME-COPY
   11 XREG-RBASE REGION-ALIAS:DELTA-CELL LDR,  11 9 11 ADD,
   CP 11 0 STR,                                       \ [0] = the entry, past a long name
   14 0 MOVZ,  14 11 8 STR,
   14 9 16 LDR,  14 14 4 ORR,  14 11 16 STR,          \ the kind beside the length
   3 11 40 STR,
   9 XREG-RBASE PEND-CELL STR,  14 XREG-RBASE TKA-CELL LDR,  14 XREG-RBASE PENDTKA-CELL STR,
   14 0 MOVZ,
   14 XREG-RBASE TSIG-A-CELL STR,   14 XREG-RBASE TSIG-U-CELL STR,
   14 XREG-RBASE TCSIG-A-CELL STR,  14 XREG-RBASE TCSIG-U-CELL STR,
   14 XREG-RBASE DOESB-CELL STR,    14 XREG-RBASE TRUSTED-CELL STR,
   14 XREG-RBASE CLAUSE-CELL STR,
   14 COMP-LATCH  14 XREG-RBASE NCOMP-DISPATCH:COMP-LATCH-CELL STR,
   done B,
   s" E-SEAL-VIOLATION habu: def-open with a bad kind, a marker wid, a definition pending, CP at the code ceiling, no record room, an empty name or one reaching the code ceiling, or a name taken"
   bad EXIT-STATUS:SEAL-VIOLATION REJECT-AT
   s" E-SEAL-WORDLIST habu: def-open into a wordlist protected by the seal"
   prot EXIT-STATUS:SEAL-WORDLIST REJECT-AT
   done LBL, ;

\ body-capture ( ^u8 n -- ): LBCS is the capture `:` appends through; it grows
\ the body text block as every capture does.
: BODY-APPEND ( -- )
   LBL LBL {: bad done :}
   12 G-POP  11 G-POP                                 \ LBCS: x11 = the bytes, x12 = their count
   14 XREG-RBASE BODYLEN-CELL LDR,  15 XREG-RBASE BODY-TEXT:CAP-CELL LDR,
   14 15 CMP,  C-HI bad BCOND,                        \ BODYLEN is already past the text capacity
   15 0 MOVN,  15 15 14 SUB,                          \ x15 = 2^64 - 1 - BODYLEN
   12 15 CMP,  C-CS bad BCOND,                        \ BODYLEN + u + 1 wraps
   LBCS LABEL@ BL,
   done B,
   s" E-SEAL-VIOLATION habu: body-capture past the body text capacity or wrapping"
   bad EXIT-STATUS:SEAL-VIOLATION REJECT-AT
   done LBL, ;

\ ( ^u8 n -- ): the span into the cells aoff and uoff while a
\ definition is pending.
: PENDING-SPAN ( str n n -- ) {: text:str aoff:n uoff:n :}
   A64ICODE:LBL A64ICODE:LBL {: bad done :}
   12 RT:G-POP  11 RT:G-POP
   9 XREG-RBASE PEND-CELL A64ICODE:LDR,  9 bad A64ICODE:CBZ,
   11 XREG-RBASE aoff A64ICODE:STR,  12 XREG-RBASE uoff A64ICODE:STR,
   done A64ICODE:B,
   text bad EXIT-STATUS:SEAL-VIOLATION REJECT-AT
   done A64ICODE:LBL, ;

\ trust-sig! ( ^u8 n -- )
: TRUST-SIG ( -- )
   s" E-SEAL-VIOLATION habu: trust-sig! with no definition pending"
   TSIG-A-CELL TSIG-U-CELL PENDING-SPAN ;

\ created-sig! ( ^u8 n -- )
: CREATED-SIG ( -- )
   s" E-SEAL-VIOLATION habu: created-sig! with no definition pending"
   TCSIG-A-CELL TCSIG-U-CELL PENDING-SPAN ;

\ The close def-close runs; PEND-CELL clears last.
: NATIVE-CLOSE ( -- )
   C-CLEAR-TRUSTED-STATE
   C-CLEAR-LOCALS
   9 0 MOVZ,  9 XREG-RBASE PEND-CELL STR, ;

\ def-close ( -- )
: DEF-CLOSE ( -- )
   LBL LBL LBL {: bad done nolast :}
   9 XREG-RBASE PEND-CELL LDR,  9 bad CBZ,
   10 XREG-RBASE NCOMP-DISPATCH:COMP-LATCH-CELL LDR,  10 bad CBZ,
   10 9 16 LDR,  10 10 DKIND:MASK ANDI,  10 nolast CBZ,   \ a published body that pushes a cell is the slot `does>` patches (LDOESPATCH), set after the body as the kernel's definers set it
   11 DKIND:CAST LIT64,  10 11 CMP,  C-EQ nolast BCOND,
   9 XREG-RBASE LASTC-CELL STR,
   nolast LBL,
   NATIVE-CLOSE
   done B,
   s" E-SEAL-VIOLATION habu: def-close with no definition pending or no compiler latched"
   bad EXIT-STATUS:SEAL-VIOLATION REJECT-AT
   done LBL, ;

;package

package ENGINE-EMIT

\ DRAIN-PRETRUST ( -- ): for each pending pre-trust defer, last slot first,
\ calls `trust-decl` with the slot's name and signature, then the target
\ owner's `checker-defer` with the name, and drops the slot; a target with no
\ `checker-defer` ends the drain. Runs once, after checker.f defines both
\ words. The band count is the loop state, so it survives the checker BLR
\ calls. A framed prim (FPRIM).
: BDRAINPRETRUST ( -- )
   LBL LBL {: loop done :}
   loop LBL,
      12 PD-TABLE-OFF LIT64,  12 XREG-RBASE 12 ADD,  13 12 0 LDR,  13 done CBZ,   \ remaining==0 -> done
      DEF-TRUST:FIND                                  \ x11 = trust-decl XT (clobbers x12-x16)
      12 PD-TABLE-OFF LIT64,  12 XREG-RBASE 12 ADD,  13 12 0 LDR,  13 13 1 SUBI,  \ index = remaining-1
      15 PD-SLOT MOVZ,  15 13 15 MUL,  14 12 PD-SLOTS-REL ADDI,  14 14 15 ADD,   \ x14 = slot base (x11 preserved)
      9 14 PD-NAME-OFF ADDI,  9 G-PUSH   9 14 PD-NLEN-OFF LDR,  9 G-PUSH
      9 14 PD-SIG-OFF ADDI,   9 G-PUSH   9 14 PD-SLEN-OFF LDR,  9 G-PUSH
      C-CALL-X11-SAVED
      NCOMP-DISPATCH:DECL-DEFER-OFF done DECL-OWNER:TARGET  \ x11 = target defer XT
      12 PD-TABLE-OFF LIT64,  12 XREG-RBASE 12 ADD,  13 12 0 LDR,  13 13 1 SUBI,
      15 PD-SLOT MOVZ,  15 13 15 MUL,  14 12 PD-SLOTS-REL ADDI,  14 14 15 ADD,
      9 14 PD-NAME-OFF ADDI,  9 G-PUSH   9 14 PD-NLEN-OFF LDR,  9 G-PUSH
      C-CALL-X11-SAVED
      12 PD-TABLE-OFF LIT64,  12 XREG-RBASE 12 ADD,  13 12 0 LDR,  13 13 1 SUBI,  13 12 0 STR,
      loop B,
   done LBL, ;

public
\ `immediate` writes one flag cell of the record just published and emits
\ nothing, through the alias. The imm-mark primitive's body is this word too.
: C-IMMEDIATE ( -- )
   9 NDICT 0 ADDI,  9 9 1 SUBI,  10 DREC MOVZ,  9 9 10 MUL,  9 DBASE 9 ADD,
   11 XREG-RBASE REGION-ALIAS:DELTA-CELL LDR,  11 9 11 ADD,   \ x11 = the record through the alias
   10 9 16 LDR,  10 10 DNAME-IMM ORRI,  10 11 16 STR, ;

private

\ Blocks this thread for good: a poll of no descriptors with no timeout,
\ again after each signal that ends it. Linux's ppoll takes a NULL timespec
\ for none, Darwin's poll -1.
: EXIT-WAIT, ( -- )
   LBL {: again:label :}
   again LBL,  0 0 MOVZ,  1 0 MOVZ,
   HB-TARGET-LINUX? IF
      2 0 MOVZ,  3 0 MOVZ,  4 0 MOVZ,  NR-POLL SYS,  again B,  exit
   THEN
   HB-TARGET-MACOS? HB-TARGET-IOS? or IF 2 0 MOVN,  NR-POLL SYS,  again B,  exit THEN
   TARGET-UNKNOWN ;

\ LEXITHOOK: EXIT-HOOK-CELL's trampoline, BL-called with the code in x0; it
\ keeps x0 and LR only. The vector and the owner cell are the main region's, at
\ DATA-VA; the handler chain it empties is this thread's. The thread that claims
\ EXIT-OWNER-CELL runs the vector, again on an action's `die`; any other blocks.
: EMIT-EXITHOOK ( -- )
   LBL LBL {: nohk:label end:label :}
   LBL {: owned:label :}
   s" (LEXITHOOK)" LEXITHOOK LABEL@ LABEL>N end LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   LEXITHOOK LABEL@ LBL,
   11 0 MAIN-ADDRESS,
   12 EXIT-OWNER-CELL MOVZ,  12 11 12 ADD,
   9 0 MOVZ,  9 XREG-RBASE 12 CASAL,
   9 owned CBZ,  9 XREG-RBASE CMP,  C-EQ owned BCOND,
   EXIT-WAIT,
   owned LBL,
   9 11 EXIT-HOOK-CELL LDR,  9 nohk CBZ,
   0 11 EXIT-CODE-CELL STR,
   RECORD-OPEN,  SP SP 16 SUBI,  0 SP 0 STR,
   10 0 MOVZ,  10 11 EXIT-HOOK-CELL STR,  10 XREG-RBASE HND-CELL STR,
   9 BLR,
   0 SP 0 LDR,  SP SP 16 ADDI,  RECORD-CLOSE,
   nohk LBL,
   RET,
   end LBL, ;

;package

package ENGINE-EMIT

public
: EM-ENTRY-ARGS ( -- )
   HB-TARGET-LINUX? IF
      13 SP 0 LDR,  14 SP 8 ADDI,
      15 13 1 ADDI,  15 15 3 LSLI,  15 14 15 ADD,
      exit
   THEN
   HB-TARGET-MACOS? HB-TARGET-IOS? or IF
      13 0 0 ADDI,  14 1 0 ADDI,  15 2 0 ADDI,
      exit
   THEN
   C-TARGET-UNKNOWN ;

public

\ The boot task's return stack and DO/LOOP frame stack. They come after the DATA
\ region because their bases are published in header cells; a task maps its own
\ pair and publishes them into its own region copy.
: EM-FRAME-STACKS ( -- )
   STACK-ABI:RETURN-BYTES 10 STACK-GUARD:EMIT-MAP
   10 XREG-RBASE STACK-ABI:RETURN-BASE-CELL STR,
   STACK-ABI:LOOP-BYTES 10 STACK-GUARD:EMIT-MAP
   10 XREG-RBASE STACK-ABI:LOOP-BASE-CELL STR,
   10 XREG-RBASE LOOPSP-CELL STR, ;

: EM-MMAP-CODE-REGION ( -- )
   \ Leaves x0 = the base code runs from and x21 = the RW alias - base; x13-x15
   \ (argc, argv, envp), x19 and x20 survive.
   HB-TARGET-LINUX? IF
      \ Shared anonymous RX pages over the image's own load; mremap of old size
      \ 0 maps them again, RX like the view it copies, and that alias goes RW.
      LBL LBL {: vfail:label vdone:label :}
      9 CODE-OFF MOVZ,  9 XREG-RBASE 9 SUB,           \ x9 = this run's image base
      10 REGION-OFF LIT64,  9 9 10 ADD,               \ x9 = region base
      0 9 0 ADDI,  3 MAP-ANON-SHARED-FIXED LIT64,  11 REGION LIT64,  vfail LIBC-OS:REGION-PAIR
      21 10 9 SUB,  0 9 0 ADDI,  vdone B,
      vfail LBL,
         3 REGION LIT64,
         s" hb: mapping the code region failed; raise the address-space limit (ulimit -v) above its size in bytes:"
         EXIT-STATUS:SYSTEM 3 DIE-LINE-VALUE,
      vdone LBL,
   ELSE
      \ A macOS image is placed by ASLR and reserves no region: hint it at
      \ __text + REGION-OFF, past the image's last segment, and take any base.
      LBL LBL LBL LBL {: rok:label rvok:label afail:label adone:label :}
      6 REGION-OFF LIT64,  6 XREG-RBASE 6 ADD,
      9 PROT-PAGE-MAX 1 - MOVZ,  6 6 9 ADD,
      9 PROT-PAGE-MAX negate LIT64,  6 6 9 AND,    \ x6 = page-aligned canonical hint
      9 CODE-OFF MOVZ,  9 XREG-RBASE 9 SUB,        \ x9 = this run's image base
      7 9 $1B0 LDR,  8 9 $80 LDR,  7 7 8 SUB,
      8 9 $1B8 LDR,
      7 7 8 ADD,                                   \ x7 = final segment end offset
      7 9 7 ADD,
      8 PROT-PAGE-MAX 1 - MOVZ,  7 7 8 ADD,
      8 PROT-PAGE-MAX negate LIT64,  7 7 8 AND,
      6 7 CMP,  6 6 7 C-HI CSEL,                   \ x6 = the higher of hint and image end
      \ PROT-PAGE-MAX spare bytes let the base round up to PROT-PAGE-MAX when
      \ the kernel aligns it only to a page.
      0 6 0 ADDI,  1 REGION PROT-PAGE-MAX + LIT64,  2 3 MOVZ,  3 MAP-ANON-PRIVATE LIT64,  4 0 MOVN,  5 0 MOVZ,
      NR-MMAP SYS,
      \ Darwin sets the carry flag on a failed call, so a failed mapping is
      \ read from the flag, not guessed from the shape of x0.
      C-CC rok BCOND,
         3 REGION PROT-PAGE-MAX + LIT64,
         s" hb: mapping the code region failed; raise the address-space limit (ulimit -v) above its size in bytes:"
         EXIT-STATUS:SYSTEM 3 DIE-LINE-VALUE,
      rok LBL,
      9 PROT-PAGE-MAX 1 - MOVZ,  0 0 9 ADD,
      9 PROT-PAGE-MAX negate LIT64,  0 0 9 AND,    \ page-aligned region base
      \ Region-to-text calls are relocated, so any base serves whose region
      \ lies within BL-REACH of __text. x0 (region base) survives.
      9 REGION LIT64,  9 0 9 ADD,  9 9 XREG-RBASE SUB,
      5 BL-REACH LIT64,  9 5 CMP,
      C-CC rvok BCOND,
         s" E-BL-RANGE habu: code region out of BL range" EXIT-STATUS:BL-RANGE DIE-LINE,
      rvok LBL,
      \ The anonymous pages become the RX view, and the RW alias is remapped
      \ from them.
      SP SP 32 SUBI,  13 SP 0 STR,  14 SP 8 STR,  15 SP 16 STR,  0 SP 24 STR,
      16 XREG-RBASE 0 ADDI,  11 REGION LIT64,  false afail LIBC-OS:REGION-REMAP
      21 0 0 ADDI,
      0 SP 24 LDR,  1 REGION LIT64,  2 5 MOVZ,  NR-MPROTECT SYS,
      C-CS afail BCOND,
      13 SP 0 LDR,  14 SP 8 LDR,  15 SP 16 LDR,  0 SP 24 LDR,  SP SP 32 ADDI,
      adone B,
      afail LBL,
         s" hb: mapping the code region's writable alias failed; raise the address-space limit (ulimit -v)"
         EXIT-STATUS:SYSTEM DIE-LINE,
      adone LBL,
   THEN ;

;package

package ENGINE-EMIT

public
: EM-MMAP-DATA-REGION ( -- )
   LBL {: dvok :}
   0 DATA-VA LIT64,  1 DATA-SIZE LIT64,  2 3 MOVZ,  3 MAP-DATA-RESERVE LIT64,  4 0 MOVN,  5 0 MOVZ,
   NR-MMAP SYS,
   5 DATA-VA LIT64,  0 5 CMP,
   C-EQ dvok BCOND,
      3 DATA-SIZE LIT64,
      s" hb: mapping the fixed data region failed; raise the address-space limit (ulimit -v) above its size in bytes:"
      EXIT-STATUS:SYSTEM 3 DIE-LINE-VALUE,
   dvok LBL, ;

;package

package RELOC-EMIT
public

\ A call builds the index at most once and grows the entries at most once, each a
\ mapping and a release, so four 32-byte notes hold all it makes.
208 constant MARK-NOTED
216 constant MARK-GIVEN
224 constant MARK-LR
240 constant MARK-NOTES
MARK-NOTES 16 cells + constant MARK-FRAME-BYTES

\ Saves x0-x17: its callers, framed primitives, are mid-word. The hook's word
\ MARK-REPORT calls may write any register a call may.
\ SP+192 holds the entries the table must hold on return; SP+200 is zero for a
\ declaration and nonzero for a request for room, whose count is the saved x10.
: MARK-SAVE ( -- )
   SP SP MARK-FRAME-BYTES SUBI,
   18 0 ?do i SP i cells STR, loop
   31 SP 200 STR,  31 SP MARK-NOTED STR, ;

: MARK-RESTORE ( -- )
   18 0 ?do i SP i cells LDR, loop
   SP SP MARK-FRAME-BYTES ADDI, RET, ;

\ Writes the next note, kind, x(a0), x(a1) and x(ans), 31 for 0; MARK-NOTE+
\ counts it, so a release is noted before its call. Clobbers x6, x7 and x9.
: MARK-NOTE ( n n n n -- ) {: kind:n a0:n a1:n ans:n :}
   6 SP MARK-NOTED LDR,  6 6 5 LSLI,  7 SP 0 ADDI,  6 7 6 ADD,
   6 6 MARK-NOTES ADDI,
   9 kind MOVZ,  9 6 0 STR,
   a0 6 8 STR,  a1 6 16 STR,  ans 6 24 STR, ;

: MARK-NOTE+ ( -- )
   7 SP MARK-NOTED LDR,  7 7 1 ADDI,  7 SP MARK-NOTED STR, ;

\ The old mapping stayed: releases the new one at x0, x1 bytes, in its note,
\ and goes to full.
: MARK-DISCARD ( label -- ) {: full:label :}
   PROVIDED-XT:MEM-MUNMAP 0 1 31 MARK-NOTE
   NR-MUNMAP SYS,  0 full CBNZ,  MARK-NOTE+  full B, ;

\ Gives each note to PROVIDED-XT:MEMORY-CELL's word, ret and fp from the calling
\ primitive's frame record, with the lock let go: the word may mark cells.
: MARK-REPORT ( -- )
   LBL LBL LBL {: next:label given:label none:label :}
   7 SP MARK-NOTED LDR,  7 none CBZ,
   30 SP MARK-LR STR,  31 SP MARK-GIVEN STR,
   next LBL,
      6 SP MARK-GIVEN LDR,  7 SP MARK-NOTED LDR,  6 7 CMP,  C-CS given BCOND,
      16 PROVIDED-XT:MEMORY-CELL ABI-WORD,  16 16 0 LDR,  16 given CBZ,
      7 6 1 ADDI,  7 SP MARK-GIVEN STR,
      6 6 5 LSLI,  7 SP 0 ADDI,  6 7 6 ADD,  6 6 MARK-NOTES ADDI,
      9 6 0 LDR,  9 G-PUSH
      9 6 8 LDR,  9 G-PUSH
      9 6 16 LDR,  9 G-PUSH
      9 0 MOVZ,  9 G-PUSH  9 G-PUSH  9 G-PUSH  9 G-PUSH
      9 6 24 LDR,  9 G-PUSH
      9 ENGINE-GPR:A64-FRAME 8 LDR,  9 G-PUSH
      9 ENGINE-GPR:A64-FRAME 0 LDR,  9 G-PUSH
      16 BLR,
      next B,
   given LBL,
   30 SP MARK-LR LDR,
   none LBL, ;

\ x16 = the table's base from SP+184, the open image's base. SYS, clobbers
\ x16: reload after each.
: MARK-HEADER ( -- )
   16 SP 184 LDR,
   4 RELOC:XTCELL-N-CELL LIT64, 4 16 4 ADD, ;

\ One owner serializes lookup and publication, including backing replacement.
\ x16 is the table's base; all registers touched here are MARK-SAVE'd.
: MARK-LOCK ( -- )
   LBL {: retry:label :}
   17 16 ADDRESS-CELLS:LOCK-CELL ADDI,
   7 1 MOVZ,
   retry LBL, 6 0 MOVZ,
   6 7 17 CASAL,
   6 retry CBNZ, ;

: MARK-UNLOCK ( -- )
   17 16 ADDRESS-CELLS:LOCK-CELL ADDI,
   6 0 MOVZ, 6 17 STLR, ;

\ Reacquire the entries' backing after SYS,. Only ordinals live in the index, so
\ moving this backing does not invalidate any entry.
: MARK-ENTRIES ( -- )
   5 4 ADDRESS-CELLS:BASE-FIELD LDR,
   11 4 ADDRESS-CELLS:MODE-FIELD LDR,
   LBL {: mapped:label :}
   11 mapped CBNZ, 5 16 5 ADD, mapped LBL, ;

\ x8 = owned index mapping; x10 = slot capacity on return. Requested bytes
\ and geometric rounding are bounded separately. An incoming snapshot pointer
\ is cleared without entering here: only this process can own the mapping.
: INDEX-SHAPE ( label -- ) {: bad:label :}
   8 0 CMPI, C-LE bad BCOND,
   6 8 7 ANDI, 6 bad CBNZ,
   7 $7FFFFFFFFFFFFFFF ADDRESS-CELLS:INDEX-HEADER - LIT64,
   8 7 CMP, C-HI bad BCOND,
   10 8 ADDRESS-CELLS:INDEX-SLOTS LDR,
   10 2 CMPI, C-LT bad BCOND,
   7 ADDRESS-CELLS:INDEX-MAX-SLOTS LIT64, 10 7 CMP, C-HI bad BCOND,
   7 10 1 SUBI, 6 10 7 AND, 6 bad CBNZ,
   6 $7FFFFFFFFFFFFFFF LIT64, 6 6 8 SUB,
   7 10 3 LSLI, 7 7 ADDRESS-CELLS:INDEX-HEADER ADDI,
   7 6 CMP, C-HI bad BCOND, ;

\ x8 = index, x10 = slots, x5 = current entries, x13 = entry count, x12 = key.
\ A slot holds ordinal+1; compare the exact offset in that authoritative entry.
\ Return x7 = tagged entry on a hit, or x6 = empty slot / x11 = its bucket.
\ Probe at most the capacity even if a malformed derived table has no hole.
: INDEX-PROBE ( label label label -- ) {: hit:label miss:label bad:label :}
   LBL {: probe:label :}
   7 $9E3779B97F4A7C15 LIT64, 11 12 7 MUL,
   7 11 32 LSRI, 11 11 7 EOR,
   17 10 1 SUBI, 11 11 17 AND, 14 10 0 ADDI,
   probe LBL,
      14 bad CBZ,
      6 11 3 LSLI, 6 8 6 ADD, 6 6 ADDRESS-CELLS:INDEX-HEADER ADDI,
      9 6 0 LDR, 9 miss CBZ,
      9 9 1 SUBI, 9 13 CMP, C-CS bad BCOND,
      7 9 3 LSLI, 7 5 7 ADD, 7 7 0 LDR,
      9 RELOC:XTCELL-OFF-MASK LIT64, 9 7 9 AND,
      9 12 CMP, C-EQ hit BCOND,
      11 11 1 ADDI, 11 11 17 AND,
      14 14 1 SUBI, probe B, ;

\ Build a replacement solely from the ordered entries. It is complete before the
\ old index is unmapped; failure leaves authoritative entries/header untouched.
\ Existing duplicate keys retain their first ordinal. Its slots hold the SP+192
\ entries at half load.
\ Stack scratch: 144 new slots, 152 new map, 160 incoming key, 168 old map.
: INDEX-BUILD ( label label label -- ) {: resume:label full:label bad:label :}
   LBL LBL LBL LBL LBL LBL LBL LBL LBL
   {: size:label sized:label mapped:label entries:label hole:label next:label
      built:label publish:label released:label :}
   8 SP 168 STR, 12 SP 160 STR,
   6 SP 192 LDR,
   7 ADDRESS-CELLS:INDEX-MAX-SLOTS 2 / LIT64,
   6 7 CMP, C-HI full BCOND,
   7 6 1 LSLI, 10 2 MOVZ,
   size LBL, 10 7 CMP, C-CS sized BCOND,
      6 ADDRESS-CELLS:INDEX-MAX-SLOTS 2 / LIT64,
      10 6 CMP, C-HI full BCOND,
      10 10 1 LSLI, size B,
   sized LBL,
   10 SP 144 STR,
   0 0 MOVZ, 1 10 3 LSLI, 1 1 ADDRESS-CELLS:INDEX-HEADER ADDI,
   2 3 MOVZ, 3 MAP-ANON-PRIVATE LIT64, 4 0 MOVN, 5 0 MOVZ,
   NR-MMAP SYS, C-CS full BCOND,
   0 mapped CBNZ,
      1 SP 144 LDR, 1 1 3 LSLI, 1 1 ADDRESS-CELLS:INDEX-HEADER ADDI,
      NR-MUNMAP SYS, full B,
   mapped LBL,
   1 SP 144 LDR, 1 1 3 LSLI, 1 1 ADDRESS-CELLS:INDEX-HEADER ADDI,
   PROVIDED-XT:MEM-MAP-ANON 1 31 0 MARK-NOTE  MARK-NOTE+
   0 SP 152 STR, 8 0 0 ADDI,
   MARK-HEADER MARK-ENTRIES
   10 SP 144 LDR,
   10 8 ADDRESS-CELLS:INDEX-SLOTS STR,
   13 8 ADDRESS-CELLS:INDEX-COUNT STR,
   3 0 MOVZ,
   entries LBL, 3 13 CMP, C-CS built BCOND,
      7 3 3 LSLI, 7 5 7 ADD, 12 7 0 LDR,
      7 RELOC:XTCELL-OFF-MASK LIT64, 12 12 7 AND,
      next hole bad INDEX-PROBE
   hole LBL, 7 3 1 ADDI, 7 6 0 STR,
   next LBL, 3 3 1 ADDI, entries B,
   built LBL,
   0 SP 168 LDR, 0 publish CBZ,
   1 0 ADDRESS-CELLS:INDEX-SLOTS LDR,
   1 1 3 LSLI, 1 1 ADDRESS-CELLS:INDEX-HEADER ADDI,
   PROVIDED-XT:MEM-MUNMAP 0 1 31 MARK-NOTE
   NR-MUNMAP SYS, 0 released CBZ,
      0 SP 152 LDR, 1 SP 144 LDR,
      1 1 3 LSLI, 1 1 ADDRESS-CELLS:INDEX-HEADER ADDI,
      full MARK-DISCARD
   released LBL,
   MARK-NOTE+  MARK-HEADER
   publish LBL,
   8 SP 152 LDR, 8 16 ADDRESS-CELLS:INDEX-CELL STR,
   12 SP 160 LDR,
   MARK-ENTRIES
   resume B, ;

\ The entry was written and every fallible allocation/release is over. Publish
\ its derived entry and finally the live count while still holding the mutex.
: MARK-COMMIT-INDEX ( -- )
   8 16 ADDRESS-CELLS:INDEX-CELL LDR,
   11 SP 176 LDR, 7 11 3 LSLI,
   7 8 7 ADD, 7 7 ADDRESS-CELLS:INDEX-HEADER ADDI,
   13 13 1 ADDI, 13 7 0 STR,
   13 8 ADDRESS-CELLS:INDEX-COUNT STR,
   13 4 0 STR, ;

\ (MARK) spans [LMARK, end) as one sealed record: xt!'s direct BL lands on its entry.
: EMIT-MARK ( -- )
   LBL LBL LBL LBL LBL LBL LBL LBL LBL LBL LBL LBL LBL LBL LBL
   {: common:label lookup:label full:label kind:label
      ret:label shape:label mapped:label ready:label grow:label copy:label
      copied:label publish:label rebuild:label hit:label missing:label :}
   LBL LBL LBL LBL LBL LBL LBL LBL
   {: end:label one:label store:label room:label resume:label
      double:label held:label done:label :}
   s" (MARK)" LMARK LABEL@ LABEL>N end LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   LMARK LABEL@ LBL, MARK-SAVE
   15 0 MOVZ, common B,
   LSCRATCHMARK LABEL@ LBL, MARK-SAVE
   15 RELOC:XTCELL-DATA-TAG RELOC:XTCELL-SCRATCH-TAG or LIT64,
   common B,
   \ x9 = a cell of the table, x10 = the entries to make room for.
   LROOM LABEL@ LBL, MARK-SAVE
   14 1 MOVZ, 14 SP 200 STR, common B,
   LPTRMARK LABEL@ LBL, MARK-SAVE
   15 RELOC:XTCELL-DATA-TAG LIT64,
   \ x9 = the cell, unchanged on return; x15 = its kind.
   common LBL,
   \ Only a cell whole in the open image is declared, since only an image is
   \ saved: any other declaration, or a request for its room, does nothing.
   6 XREG-RBASE BOOT:IMAGE-BASE-CELL LDR,  6 done CBZ,      \ x6 = the image's base
   12 9 6 SUB,  7 RELOC:XTCELL-OFF-MAX LIT64,  12 7 CMP,  C-HI done BCOND,
   6 SP 184 STR,
   MARK-HEADER
   \ A request makes no room for a count, read unsigned, of more cells than the data space holds from its cell on: no allot of that many cells succeeds, so no mark could use the room.
   6 SP 200 LDR, 6 held CBZ,
      6 DATA-SIZE LIT64, 6 6 12 SUB, 6 6 3 LSRI,
      7 SP 80 LDR, 7 6 CMP, C-HI done BCOND,
   held LBL,
   MARK-LOCK
   6 4 ADDRESS-CELLS:MAGIC-FIELD LDR,
   7 ADDRESS-CELLS:MAGIC LIT64, 6 7 CMP, C-NE shape BCOND,
   13 4 0 LDR, 10 4 ADDRESS-CELLS:CAP-FIELD LDR,
   7 ADDRESS-CELLS:MAX-ENTRIES LIT64,
   10 shape CBZ, 10 7 CMP, C-HI shape BCOND,
   13 10 CMP, C-HI shape BCOND,
   5 4 ADDRESS-CELLS:BASE-FIELD LDR,
   11 4 ADDRESS-CELLS:MODE-FIELD LDR,
   11 1 CMPI, C-EQ mapped BCOND, C-HI shape BCOND,
   6 DATA-SIZE LIT64, 5 6 CMP, C-HI shape BCOND,
   6 6 5 SUB, 6 6 3 LSRI, 10 6 CMP, C-HI shape BCOND,
   5 16 5 ADD, ready B,
   mapped LBL,
   5 0 CMPI, C-LE shape BCOND,
   6 5 7 ANDI, 6 shape CBNZ,
   6 $7FFFFFFFFFFFFFFF LIT64, 6 6 5 SUB, 6 6 3 LSRI,
   10 6 CMP, C-HI shape BCOND,
   ready LBL,
   \ A declaration wants one more entry than the table holds, a request its count more.
   6 1 MOVZ,
   7 SP 200 LDR, 7 one CBZ,
      6 SP 80 LDR,
      7 ADDRESS-CELLS:MAX-ENTRIES LIT64, 7 7 13 SUB,
      6 7 CMP, C-HI full BCOND,
   one LBL,
   6 13 6 ADD, 6 SP 192 STR,
   7 SP 200 LDR, 7 room CBNZ,
   8 16 ADDRESS-CELLS:INDEX-CELL LDR, 8 rebuild CBZ,
   shape INDEX-SHAPE
   7 8 ADDRESS-CELLS:INDEX-COUNT LDR,
   7 13 CMP, C-NE rebuild BCOND,
   7 10 1 LSRI, 13 7 CMP, C-HI shape BCOND,
   lookup LBL,
   8 16 ADDRESS-CELLS:INDEX-CELL LDR,
   10 8 ADDRESS-CELLS:INDEX-SLOTS LDR,
   hit missing shape INDEX-PROBE
   \ A cell declared again keeps one entry, since a second would relocate it
   \ twice; a second kind stops the process.
   hit LBL,
      6 12 15 ORR, 7 6 CMP, C-EQ ret BCOND, kind B,
   missing LBL,
      7 13 1 ADDI, 6 10 1 LSRI, 7 6 CMP, C-HI rebuild BCOND,
      11 SP 176 STR,
      10 4 ADDRESS-CELLS:CAP-FIELD LDR,
      13 10 CMP, C-EQ grow BCOND,
   store LBL,
      6 13 3 LSLI, 6 5 6 ADD, 7 12 15 ORR, 7 6 0 STR,
      MARK-COMMIT-INDEX ret B,
   \ Returns once the entries and the index both hold the SP+192 entries; a
   \ growth or a rebuild comes back here, and neither is asked for twice.
   room LBL,
      10 4 ADDRESS-CELLS:CAP-FIELD LDR,
      6 SP 192 LDR, 6 10 CMP, C-HI grow BCOND,
      8 16 ADDRESS-CELLS:INDEX-CELL LDR, 8 rebuild CBZ,
      shape INDEX-SHAPE
      7 8 ADDRESS-CELLS:INDEX-COUNT LDR,
      7 13 CMP, C-NE rebuild BCOND,
      6 SP 192 LDR, 7 10 1 LSRI, 6 7 CMP, C-HI rebuild BCOND,
      ret B,
   rebuild LBL,
      resume full shape INDEX-BUILD
   resume LBL,
      6 SP 200 LDR, 6 room CBNZ, lookup B,
   grow LBL,
      \ Doubles x10, the capacity, until it holds the SP+192 entries. Overflow
      \ checks precede doubling and the byte product. mmap and copying complete
      \ before publication; failure preserves the old header and entries.
      6 SP 192 LDR,
   double LBL,
      7 ADDRESS-CELLS:MAX-ENTRIES 2 / LIT64,
      10 7 CMP, C-HI full BCOND,
      10 10 1 LSLI, 10 6 CMP, C-CC double BCOND,
      10 SP 144 STR,
      0 0 MOVZ, 1 10 3 LSLI, 2 3 MOVZ,
      3 MAP-ANON-PRIVATE LIT64, 4 0 MOVN, 5 0 MOVZ,
      NR-MMAP SYS, C-CS full BCOND,
      0 copied CBNZ,
      10 SP 144 LDR, 1 10 3 LSLI, NR-MUNMAP SYS, full B,
   copied LBL,
      1 SP 144 LDR, 1 1 3 LSLI,
      PROVIDED-XT:MEM-MAP-ANON 1 31 0 MARK-NOTE  MARK-NOTE+
      0 SP 152 STR, 17 0 0 ADDI,
      MARK-HEADER
      5 4 ADDRESS-CELLS:BASE-FIELD LDR,
      11 4 ADDRESS-CELLS:MODE-FIELD LDR,
      LBL {: source:label :} 11 source CBNZ, 5 16 5 ADD, source LBL,
      14 0 MOVZ,
   copy LBL, 14 13 CMP, C-CS publish BCOND,
      6 14 3 LSLI, 7 5 6 ADD, 7 7 0 LDR,
      6 17 6 ADD, 7 6 0 STR,
      14 14 1 ADDI, copy B,
   publish LBL,
      \ An owned mapping is released only after the replacement is complete.
      \ A failed release discards the replacement and leaves the old view live.
      LBL LBL {: commit:label released:label :}
      11 commit CBZ,
      0 5 0 ADDI, 1 4 ADDRESS-CELLS:CAP-FIELD LDR, 1 1 3 LSLI,
      PROVIDED-XT:MEM-MUNMAP 0 1 31 MARK-NOTE
      NR-MUNMAP SYS, 0 released CBZ,
      0 SP 152 LDR, 1 SP 144 LDR, 1 1 3 LSLI,
      full MARK-DISCARD
   released LBL,
      MARK-NOTE+  MARK-HEADER
   commit LBL,
      5 SP 152 LDR, 10 SP 144 LDR,
      5 4 ADDRESS-CELLS:BASE-FIELD STR,
      10 4 ADDRESS-CELLS:CAP-FIELD STR,
      11 1 MOVZ, 11 4 ADDRESS-CELLS:MODE-FIELD STR,
      6 SP 200 LDR, 6 room CBNZ, store B,
   full LBL,
      \ Every branch here leaves the header, entries and index whole, so the throw is
      \ safe to catch.
      MARK-HEADER MARK-UNLOCK  MARK-REPORT
      9 -9855 A64ICODE:LIT64,  CRASH:LFAULTREC A64ICODE:LABEL@ A64ICODE:B,
   shape A64ICODE:LBL,
      s" E-XTCELL habu: invalid address-cell storage header" EXIT-STATUS:ADDRESS-CELL CRASH:DIE-LINE,
   kind A64ICODE:LBL,
      s" E-XTKIND habu: address cell kind mismatch" EXIT-STATUS:ADDRESS-CELL CRASH:DIE-LINE,
   ret A64ICODE:LBL, MARK-UNLOCK  MARK-REPORT
   done A64ICODE:LBL, MARK-RESTORE
   end A64ICODE:LBL,  A64ICODE:DATA-AFTER, ;

: BPTRCELLMARK ( -- )
   A G-POP
   LPTRMARK LABEL@ BL, ;

: BSCRATCHCELLMARK ( -- )
   A G-POP
   LSCRATCHMARK LABEL@ BL, ;

\ cell-mark-room ( ^a n -- ): the open image's table, when ^a lies in it, takes
\ n more declarations without growing, or throws E-XTCELL-GROW with its entries
\ as they were. Nothing holds the room: a declaration made since uses it. A
\ count the data space cannot hold from ^a on, a negative one too, asks for
\ none.
: BCELLMARKROOM ( -- )
   B G-POP  A G-POP
   LROOM LABEL@ BL, ;

\ While a build writes an image, a store into this engine's header goes to the
\ same offset in the image, and marks the cell: its address goes to the cell
\ ROUTED-BYTES below it and to the cell below the image, in the band the build
\ maps there. Clobbers x12 and x13, as the store's guard does.
: ROUTE-HEADER ( n -- ) {: reg:n :}
   LBL {: own:label :}
   13 reg XREG-RBASE SUB,  12 DATA-START LIT64,  13 12 CMP,  C-CS own BCOND,
   12 XREG-RBASE BOOT:IMAGE-BASE-CELL LDR,  12 own CBZ,
   reg 12 13 ADD,
   13 12 8 SUBI,  reg 13 0 STR,
   12 ROUTED-BYTES LIT64,  13 reg 12 SUB,  reg 13 0 STR,
   own LBL, ;

\ xt! ( q ^q -- ): store an execution token into a persisted cell and declare
\ the cell. `defer` and `is` declare cells known at compile time; a table of
\ dispatch cells picks its cell at run time, so only the store knows. The
\ declaration runs first, so a cell LMARK rejects is never written; LMARK wants
\ the cell in x9, so the token is parked in x11 (scratch here; LMARK preserves
\ x9 and saves the rest). Registered framed: LMARK is a BL.
: BXTSTORE ( -- )
   B G-POP  A G-POP
   B ROUTE-HEADER
   C A 0 ADDI,                                      \ x11 = the token
   A B 0 ADDI,                                      \ x9 = the cell, for LMARK
   LMARK LABEL@ BL,
   C B 0 STR, ;

\ ptr-cell! ( a ^ -- ): BXTSTORE for a DATA-pointer cell.
: BPTRCELLSTORE ( -- )
   B G-POP  A G-POP
   B ROUTE-HEADER
   C A 0 ADDI,                                      \ x11 = the pointer
   A B 0 ADDI,                                      \ x9 = the cell, for LPTRMARK
   LPTRMARK LABEL@ BL,
   C B 0 STR, ;

;package

package ENGINE-EMIT

public

: EM-TEXT-SIZE ( -- )
   9 XREG-RBASE RBASE-CELL LDR,  9 10 TEXT-SIZE,  9 XREG-RBASE TEXT-SIZE-CELL STR, ;

;package

\ The def-abort and stack-clear bodies; FPRIM frames x30 around each.
package DEFWRITE

public

: DEF-ABORT ( -- )
   EM-ABORT-COMPILE-STATE ;

: STACK-CLEAR ( -- )
   XDS XREG-RBASE S0-CELL LDR, ;

;package

package ENGINE-EMIT
private

\ In x9/x10 = the token; out x13 = 0, or the FIND flags with x11 = code, x12 =
\ body-len and x5 = the record. Two distinct records bind nothing: x6 = 2.
: EMIT-FIND-USED ( -- )
   LBL LBL LBL LBL LBL LBL LBL LBL LBL LBL LBL
   LBL LBL LBL LBL LBL LBL LBL LBL LBL
   {: qscan:label qnone:label ret:label uloop:label mloop:label member:label
      ninl:label ncmp:label nmatch:label unext:label udone:label
      lscan:label kloop:label knext:label ploop:label pnext:label pinl:label
      pcmp:label pmatch:label pamb:label :}
   LBL {: end:label :}
   s" (FINDUSED-CORE)" LFINDUSED-CORE LABEL@ LABEL>N end LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   LFINDUSED-CORE LABEL@ LBL,
   13 0 MOVZ,
   17 0 MOVZ,
   6 0 MOVZ,                                                        \ the match count every exit answers
   qscan LBL,
      17 10 CMP,  C-GE qnone BCOND,
      14 9 17 ADD,  14 14 0 LDRB,  14 $3A CMPI,  C-EQ ret BCOND,   \ colon -> not a bare tail; miss
      17 17 1 ADDI,  qscan B,
   qnone LBL,
   14 USE-DEPTH-CELL LIT64,  14 XREG-RBASE 14 ADD,  8 14 0 LDR,
   8 ret CBZ,
   7 USE-WIDS-OFF LIT64,  7 XREG-RBASE 7 ADD,
   14 XREG-RBASE HIDXP-CELL LDR,  14 lscan CBZ,                          \ no table -> the scan answers
   9 10 15 4 5 17 C-HIDX-HASH                                      \ x15 = folded-name hash, once
   16 0 MOVZ,  6 0 MOVZ,                                            \ x16 = matched record (0=none), x6 = match count
   3 0 MOVZ,                                                        \ x3 = used-wid index
   kloop LBL,
      3 8 CMP,  C-GE udone BCOND,
      2 3 3 LSLI,  2 7 2 ADD,  2 2 0 LDR,
      5 15 2 4 C-HIDX-SLOT,                                        \ x5 = the wid's first slot
      4 HIDX-SLOTS LIT64,                                          \ x4 = step budget
   ploop LBL,
      12 5 2 LSLI,  12 14 12 ADD,  11 12 0 LDRW,                   \ x11 = slot value (index+1)
      11 knext CBZ,                                                \ empty slot -> absent from this wid
      11 11 1 SUBI,  11 NDICT CMP,  C-GE pnext BCOND,              \ stale (truncated) index
      12 DREC MOVZ,  12 11 12 MUL,  12 DBASE 12 ADD,
      11 12 40 LDR,  11 2 CMP,  C-NE pnext BCOND,                  \ wid mismatch
      11 12 16 LDR,  11 11 DNAME-FLAG-BITS LSLI,  11 11 DNAME-FLAG-BITS LSRI,  11 10 CMP,  C-NE pnext BCOND,  \ name-len mismatch
      17 12 24 ADDI,
      11 12 16 LDR,  11 11 DNAME-EXT ANDI,  11 pinl CBZ,
         17 12 24 LDR,
      pinl LBL,
      13 0 MOVZ,
      pcmp LBL,
         \ x2 and x11 carry the two bytes, x12 is the fold scratch; the record
         \ pointer is recomputed at pmatch and the wid reloaded from USE-WIDS[x3]
         \ at pnext.
         13 10 CMP,  C-GE pmatch BCOND,
         11 17 13 ADD,  11 11 0 LDRB,
         12 11 $41 SUBI,  12 $1A CMPI,  12 C-CC CSET,  12 12 5 LSLI,  11 11 12 ORR,
         2 9 13 ADD,  2 2 0 LDRB,
         12 2 $41 SUBI,  12 $1A CMPI,  12 C-CC CSET,  12 12 5 LSLI,  2 2 12 ORR,
         11 2 CMP,  C-NE pnext BCOND,
         13 13 1 ADDI,  pcmp B,
      pmatch LBL,
         12 5 2 LSLI,  12 14 12 ADD,  12 12 0 LDRW,
         12 12 1 SUBI,  11 DREC MOVZ,  12 12 11 MUL,  12 DBASE 12 ADD,
         12 16 CMP,  C-EQ knext BCOND,                             \ same record again (same package used twice)
         6 6 1 ADDI,  6 2 CMPI,  C-GE pamb BCOND,                  \ 2nd distinct record -> ambiguous: x16 1st, x12 2nd
         16 12 0 ADDI,
   knext LBL,
      3 3 1 ADDI,  kloop B,
   pnext LBL,
      2 3 3 LSLI,  2 7 2 ADD,  2 2 0 LDR,
      4 4 1 SUBI,  4 lscan CBZ,                                    \ full wrap -> the scan answers
      5 5 1 ADDI,  12 HIDX-SLOTS 1 - LIT64,  5 5 12 AND,  ploop B,
   lscan LBL,
   16 0 MOVZ,  6 0 MOVZ,                                            \ x16 = matched record (0=none), x6 = match count
   5 DBASE 0 ADDI,  4 NDICT 0 ADDI,
   uloop LBL,
      4 udone CBZ,
      14 5 40 LDR,                                                 \ x14 = record wid
      3 0 MOVZ,
      mloop LBL,
         3 8 CMP,  C-GE unext BCOND,
         2 3 3 LSLI,  2 7 2 ADD,  15 2 0 LDR,
         15 14 CMP,  C-EQ member BCOND,
         3 3 1 ADDI,  mloop B,
      member LBL,
         15 5 16 LDR,  15 15 DNAME-FLAG-BITS LSLI,  15 15 DNAME-FLAG-BITS LSRI,  15 10 CMP,  C-NE unext BCOND,   \ name-len mismatch
         2 5 24 ADDI,
         14 5 16 LDR,  14 14 DNAME-EXT ANDI,  14 ninl CBZ,
            2 5 24 LDR,
         ninl LBL,
         17 0 MOVZ,
         ncmp LBL,
            17 10 CMP,  C-GE nmatch BCOND,
            15 2 17 ADD,  15 15 0 LDRB,
            3 15 $41 SUBI,  3 $1A CMPI,  3 C-CC CSET,  3 3 5 LSLI,  15 15 3 ORR,
            14 9 17 ADD,  14 14 0 LDRB,
            3 14 $41 SUBI,  3 $1A CMPI,  3 C-CC CSET,  3 3 5 LSLI,  14 14 3 ORR,
            15 14 CMP,  C-NE unext BCOND,
            17 17 1 ADDI,  ncmp B,
         nmatch LBL,
            6 6 1 ADDI,  12 5 0 ADDI,
            6 2 CMPI,  C-GE pamb BCOND,                            \ 2nd distinct match -> ambiguous: x16 1st, x12 2nd
            16 5 0 ADDI,
      unext LBL,  5 5 DREC ADDI,  4 4 1 SUBI,  uloop B,
   udone LBL,
   13 0 MOVZ,                                                      \ the probes used x13 as a byte index
   16 ret CBZ,
   5 16 0 ADDI,
   11 5 0 LDR,  12 5 8 LDR,
   14 5 16 LDR,
   15 14 DNAME-WIDE ANDI,  15 15 59 LSRI,
   16 14 DNAME-INT ANDI,  16 16 59 LSRI,
   15 15 16 ORR,
   14 14 DNAME-IMM ANDI,  14 14 59 LSRI,
   14 14 15 ORR,
   13 1 MOVZ,  13 13 14 ORR,
   RET,                                                            \ hit: x5 is the matched record, LFIND's own output shape
   ret LBL,  5 0 MOVZ,  RET,                                       \ every miss leaves x5 = 0, including the two that never wrote it
   pamb LBL,  13 0 MOVZ,  5 0 MOVZ,  RET,
   end LBL, ;
;package

package ENGINE-EMIT
\ LSCOPEREC: the name lookup as one leaf for every reader but the call site, in
\ the call site's order: LFIND (open package, enclosing one, global, or
\ NAME:tail), then the used publics only when LFIND missed. In: x9/x10 = the
\ token, preserved. Out: x14 = the bound record (0 when nothing binds), x16 =
\ the used publics' record (0 when none, the first of two), x17 = the second of
\ two, x15 = flags: 1 when the bound record is a seeded primitive, 2 when the
\ used publics hold two distinct records (then nothing binds and both are
\ named). Clobbers x2-x17 as the leaves do.
\ Seeded is the identity of an operator declaration's word: the boot copies the
\ primitives' records to dict[0..LNCOUNT), and every later record (a package
\ word, an EXPORT alias, a redefinition after `undefine`) sits above. An
\ operator declaration may claim its token only when the lookup bound that
\ primitive's own record.
: EMIT-SCOPE-REC ( -- )
   LBL LBL LBL LBL {: two:label have:label notseed:label end:label :}
   s" (SCOPEREC)" LSCOPEREC LABEL@ LABEL>N end LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   LSCOPEREC LABEL@ LBL,
   RECORD-OPEN,  SP SP 32 SUBI,  9 SP 0 STR,  10 SP 8 STR,
   LFIND LABEL@ BL,                                       \ x5 = the record, 0 on a miss
   5 SP 16 STR,
   9 SP 0 LDR,  10 SP 8 LDR,                             \ LFIND moved them onto a qualified tail
   LFINDUSED-CORE LABEL@ BL,                              \ x5 = the one used record, x6 = records met
   17 12 0 ADDI,
   6 2 CMPI,  C-GE two BCOND,
      16 5 0 ADDI,  17 0 MOVZ,
   two LBL,
   14 SP 16 LDR,  14 have CBNZ,
      14 5 0 ADDI,
   have LBL,
   6 2 CMPI,  15 C-GE CSET,  15 15 1 LSLI,
   14 notseed CBZ,
   12 LNCOUNT LABEL@ ADR,  12 12 0 LDR,  13 DREC MOVZ,  12 12 13 MUL,  12 DBASE 12 ADD,
   14 12 CMP,  C-CS notseed BCOND,
      13 1 MOVZ,  15 15 13 ORR,
   notseed LBL,
   9 SP 0 LDR,  10 SP 8 LDR,
   SP SP 32 ADDI,  RECORD-CLOSE,
   RET,
   end LBL, ;

;package

package ENGINE-EMIT

private
\ The uncaught-throw exit, x9 = code: one in [1,255] exits as itself; any other prints
\ "hb: uncaught throw code <n>" on fd 2 and exits EXIT-STATUS:UNCAUGHT. No RET: leaf-safe.
: EM-UNCAUGHT ( -- )
   LBL {: end:label :}
   s" (UNCAUGHT)" LUNCAUGHT LABEL@ LABEL>N end LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   LUNCAUGHT LABEL@ LBL,
   LBL LUNCRPT !  LBL LUNCPOS !  LBL LUNCLOOP !  LBL LUNCDONE !
   0 9 0 ADDI,
   \ The trampoline keeps only x0 of the caller-saved registers, so x9 and x15
   \ are re-derived from it. LUNCAUGHT never returns: no close.
   RECORD-OPEN,  LEXITHOOK LABEL@ BL,  9 0 0 ADDI,  15 0 0 ADDI,
   9 1 CMPI,    C-LT LUNCRPT LABEL@ BCOND,
   9 255 CMPI,  C-GT LUNCRPT LABEL@ BCOND,
   OS-EXIT,
   LUNCRPT LABEL@ LBL,
   1 LUNCMSG LABEL@ ADR,  0 2 MOVZ,  2 UNCMSG-LEN MOVZ,  NR-WRITE SYS,   \ "hb: uncaught throw code "
   9 15 0 ADDI,
   SP SP $20 SUBI,  12 SP $20 ADDI,
   13 $A MOVZ,  12 12 1 SUBI,  13 12 0 STRB,           \ trailing newline
   14 0 MOVZ,  9 0 CMPI,
   C-GE LUNCPOS LABEL@ BCOND,
   14 1 MOVZ,  9 SP 9 SUB,                             \ x9 = -x9 (abs); x14 = sign flag
   LUNCPOS LABEL@ LBL,
   10 $A MOVZ,
   LUNCLOOP LABEL@ LBL,                                \ unsigned: -MIN-N is MIN-N, magnitude 2^63
   11 9 10 UDIV,  13 11 10 MUL,  13 9 13 SUB,
   13 13 $30 ADDI,  12 12 1 SUBI,  13 12 0 STRB,
   9 11 0 ADDI,  9 LUNCLOOP LABEL@ CBNZ,
   14 LUNCDONE LABEL@ CBZ,
   13 $2D MOVZ,  12 12 1 SUBI,  13 12 0 STRB,          \ leading '-'
   LUNCDONE LABEL@ LBL,
   0 2 MOVZ,  1 12 0 ADDI,  2 SP $20 ADDI,  2 2 12 SUB,
   NR-WRITE SYS,                                       \ write(2, digits, len)
   0 EXIT-STATUS:UNCAUGHT MOVZ,
   OS-EXIT,
   end LBL, ;

: EM-RECOVER-EXITS ( -- )
   \ LFLOORREC: C-CRASH-DATA-RECOVER resumes a thread here, every other register
   \ as it faulted, after an access to the data stack's low guard page: a word
   \ took more cells than the stack held, and no cell under the base was
   \ touched. XDS may be under the base, so the stub empties the stack before
   \ anything runs on it (a catch restores XDS from its frame; the uncaught exit
   \ runs the exit hook on the empty stack). It throws -9851, E-UNDERFLOW: the
   \ fault is inside running code, maybe under a catch, which receives the throw.
   LBL {: end:label :}
   s" (FLOORREC)" LFLOORREC LABEL@ LABEL>N end LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   LFLOORREC LABEL@ LBL,
   XDS XREG-RBASE STACK-ABI:BASE-CELL LDR,
   9 -9851 LIT64,  LFAULTREC LABEL@ B,                  \ -9851 = E-UNDERFLOW
   end LBL, ;

\ LPLACE, a leaf (x0-x2, x9-x14 and SYS,'s registers; x15 kept), writes
\ `<path>:<line>: `, or `<path>: ` off the file's bytes, or nothing outside one.
: EM-SOURCE-PLACE ( -- )
   LBL LBL LBL LBL LBL {: noline:label nlloop:label nldone:label digloop:label done:label :}
   LBL {: end:label :}
   s" (PLACE)" LPLACE LABEL@ LABEL>N end LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   LPLACE LABEL@ LBL,
   9 XREG-RBASE SRCLOC:PATHLEN-CELL LDR,  9 done CBZ,             \ no open source file -> nothing
   2 XREG-RBASE SRCLOC:PATHLEN-CELL LDR,  1 XREG-RBASE SRCLOC:PATH-CELL LDR,  0 2 MOVZ,  NR-WRITE SYS,
   10 XREG-RBASE SRCLOC:OWNED-CELL LDR,  10 noline CBZ,           \ x10 = the file's first owned byte; none -> the path alone
   11 XREG-RBASE SRCLOC:INB-CELL LDR,  11 10 CMP,  C-CC noline BCOND,       \ the buffer starts before the file -> the path alone
   12 XREG-RBASE SRCLOC:OWNEDLEN-CELL LDR,  12 10 12 ADD,
   11 XREG-RBASE INE-CELL LDR,  11 12 CMP,  C-HI noline BCOND,    \ the buffer ends past the file -> the path alone
   11 XREG-RBASE INP-CELL LDR,
   12 1 MOVZ,                                               \ x12 = line, 1-based
   nlloop LBL,
      10 11 CMP,  C-CS nldone BCOND,
      13 10 0 LDRB,  10 10 1 ADDI,
      13 $A CMPI,  C-NE nlloop BCOND,
      12 12 1 ADDI,  nlloop B,
   nldone LBL,
   \ ":" + decimal line, built backwards in a 32-byte stack scratch.
   SP SP $20 SUBI,  14 SP $20 ADDI,
   9 $A MOVZ,
   digloop LBL,
      11 12 9 UDIV,  13 11 9 MUL,  13 12 13 SUB,
      13 13 $30 ADDI,  14 14 1 SUBI,  13 14 0 STRB,
      12 11 0 ADDI,  12 digloop CBNZ,
   13 $3A MOVZ,  14 14 1 SUBI,  13 14 0 STRB,
   2 SP $20 ADDI,  2 2 14 SUB,  1 14 0 ADDI,  0 2 MOVZ,  NR-WRITE SYS,
   SP SP $20 ADDI,
   noline LBL,
   0 2 MOVZ,  1 LPLACEEND LABEL@ ADR,  2 PLACEEND-LEN MOVZ,  NR-WRITE SYS,
   done LBL,
   RET,
   end LBL, ;

\ In x0 = the exit or throw code, the diagnostic written without its newline.
: EM-COMPILE-DIE ( -- )
   LBL {: ldie:label :}
   LBL LBL {: dpbad-end:label end:label :}
   s" (COMPILEDIE)" LCOMPILEDIE LABEL@ LABEL>N LPLACE LABEL@ LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   s" (DPBAD)" LDPBAD LABEL@ LABEL>N dpbad-end LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   s" (OVERLAY-DIE)" OVERLAY-EMIT:LDIE LABEL@ LABEL>N end LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   LCOMPILEDIE LABEL@ LBL,
   15 0 0 ADDI,                                             \ x15 = code across the write
   0 2 MOVZ,  1 LOPENNL LABEL@ ADR,  2 NL-LEN MOVZ,  NR-WRITE SYS,
   9 XREG-RBASE EVALD-CELL LDR,  9 ldie CBZ,
      9 15 0 ADDI,  LFAULTREC LABEL@ B,
   ldie LBL,
   0 15 0 ADDI,
   OS-EXIT,
   EM-SOURCE-PLACE
   \ DP-CHECK found the DP outside the data space: it throws -9850, E-DATA-SPACE.
   LDPBAD LABEL@ LBL,
   9 -9850 LIT64,  LFAULTREC LABEL@ B,                    \ -9850 = E-DATA-SPACE
   dpbad-end LBL,
   \ A writer of a record or a wid ran while a checker overlay was open, before
   \ it wrote anything: it throws -9852, E-OVERLAY-OPEN. Each code here is a
   \ literal so a host without src/lib/error.f's word still builds.
   OVERLAY-EMIT:LDIE LABEL@ LBL,
   9 -9852 LIT64,  LFAULTREC LABEL@ B,                    \ -9852 = E-OVERLAY-OPEN
   end LBL, ;

\ Growing the body text block failed: it throws -9853, E-BODY-TEXT.
\ Nothing is stored before the grow fails, so the throw is safe to catch.
: EM-BODY-GROW-DIE ( -- )
   LBL {: end:label :}
   s" (BGROWFAIL)" LBGROWFAIL LABEL@ LABEL>N end LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   LBGROWFAIL LABEL@ LBL,
   9 -9853 LIT64,  LFAULTREC LABEL@ B,                    \ -9853 = E-BODY-TEXT
   end LBL, ;

;package

package ENGINE-EMIT

\ The routines primitives and the Habu loop's helpers branch to.
: EMIT-ROUTINES ( -- )
   EM-RECOVER-EXITS
   EM-COMPILE-DIE
   EM-BODY-GROW-DIE
   EM-UNCAUGHT ;

;package

package ENGINE-EMIT
public
: EMIT-RESET-BUILDER ( -- )
   ASM-INIT  ENGINE-PRIMS:RESET ;
;package

package LABELS

: CORE ( -- )
   LBL LFIND !  LBL LDICT !
   LBL LTOK !  LBL LFLUSH !  LBL LFLUSHTO !  LBL LNCOUNT !
   LBL LBCS !
   LBL LHIDXADD !  LBL LHIDXBUILD !
   LBL HIDX-EMIT:LREBUILD !  LBL HIDX-EMIT:LFULL !  LBL HIDX-EMIT:LREKEY !
   LBL WLFIND:LENTRY !  LBL WLFIND:LPAIR !  LBL LHEADREC !
   LBL EM-DEF-OCC:LCOUNT !  LBL EM-DEF-OCC:LAPPEND !
   LBL EM-DEF-OCC:LISSUE !  LBL EM-DEF-OCC:LINIT !
   LBL EM-DEF-OCC:LBEFORE !  LBL EM-DEF-OCC:LAFTER !  LBL EM-DEF-OCC:LMATCH !
   LBL EM-DEF-OCC:LRECLAIM !
   LBL EM-DEF-OCC:LREWIND-CP !  LBL EM-DEF-OCC:LREWIND-NDICT !
   LBL RELOC-EMIT:LMARK !  LBL RELOC-EMIT:LPTRMARK !  LBL RELOC-EMIT:LSCRATCHMARK !
   LBL RELOC-EMIT:LROOM ! ;

: CONTROL ( -- )
   LBL KWDATA:LKWTRUSTDECL !  LBL KWDATA:LKWTRUSTRAW !
   LBL LFINDUSED-CORE !  LBL LSCOPEREC !
   LBL DEFWRITE:LREPLAYTRAP ! ;

: RUNTIME ( -- )
   LBL LDOESPATCH !  LBL LGENIOOUT !
   LBL LEXITHOOK !
   LBL LCRASHH !  LBL LHANDLERS-END !  LBL LFAULTREC !  LBL LSWITCH !  LBL LSWITCHED !  LBL LSIGH !  LBL LSAMPLEH !  LBL LHEX !  LBL LDIE-LINE !  LBL LFAULT-PUT !  LBL LFAULT-OWNER !  LBL LFAULT-DEC !  LBL LHDR !  LBL LTRAPH !  LBL LBPH !  LBL BP-CALLER:LBPLH !  LBL LBPSH !  LBL LBPWH ! LBL LBPCONT !
   LBL LOPENNL !
   LBL LUNCAUGHT !  LBL LUNCMSG !
   LBL LFLOORREC !
   LBL LDPBAD !
   LBL OVERLAY-EMIT:LDIE !
   LBL LBGROWFAIL !
   LBL LCOMPILEDIE !  LBL LPLACE !
   LBL LPLACEEND !  ;

public

: INIT ( -- )
   CORE
   CONTROL
   RUNTIME ;

;package

package ENGINE-EMIT

\ bare-tok-imm? ( ^u8 n -- n ): live-dictionary immediate probe for the checker.
\ Runs the interpret dispatch's LFIND on a token name and pushes flags&2, the
\ DNAME-IMM bit, so DO-TOK1 can reject a live immediate as a checked body step.
\ LFIND clobbers x3-x16 and preserves XDS (x19)/XREG-RBASE (x20); the FPRIM frame
\ holds x30 across the BL.
: BTOKIMM ( -- )
   10 G-POP  9 G-POP                   \ x10 = len (TOS), x9 = addr: LFIND's token registers
   LFIND LABEL@ BL,                    \ x13 = found | imm<<1 | int flags
   9 13 2 ANDI,
   A G-PUSH ;
;package

package ENGINE-EMIT

\ Nonzero while KERNEL emits scope-kind? for a link that writes its entries
\ (LINK-SCOPE-ENTRIES); OPEN clears it.
variable LINKED-SCOPES
\ Kind k's chain label at cell k, k from 2 to 8.
create SCOPE-SITES 9 cells allot

\ Answers kind k for the entry in A when it equals kind k's entry, a linked
\ engine's from a chain. Every test binds its next label, so the emitted bytes
\ and labels do not depend on which entries a complete runtime binds.
: SCOPE-TEST ( n label -- )
   {: k:n done:label :}
   LBL {: next:label :}
   LINKED-SCOPES @ 0<> if
      LBL dup  SCOPE-SITES k cells +  LABEL!  LBL,
      \ the adrp + add LINKER's ARM64:CODE-ADDRESS! writes, 0 until written
      5 0 MOVZ,  NOP,
      5 next CBZ,
      A 5 CMP,  C-NE next BCOND,
      A k MOVZ,  done B,
   then
   next LBL, ;

\ Entry kinds are fixed by the link's chains in code, never by source
\ declarations or writable DATA. A restored alias has the same
\ code entry and thus the same kind.
: BSCOPE-KIND ( -- )
   A G-POP
   LBL {: done:label :}
   6 done SCOPE-TEST
   7 done SCOPE-TEST
   8 done SCOPE-TEST
   5 done SCOPE-TEST
   3 done SCOPE-TEST
   4 done SCOPE-TEST
   2 done SCOPE-TEST
   A 0 MOVZ,
   done LBL,
   A G-PUSH ;

public

\ The next KERNEL emits scope-kind? to read each entry from a chain the link
\ writes at SCOPE-ENTRY-SITE after it places the product's code.
: LINK-SCOPE-ENTRIES ( -- ) -1 LINKED-SCOPES ! ;

\ The label of the chain holding kind k's entry, k from 2 to 8.
: SCOPE-ENTRY-SITE ( n -- label ) cells SCOPE-SITES + LABEL@ ;

;package

package ENGINE-EMIT
\ bare-scope-find ( ^u8 n -- nullable<n> nullable<n> nullable<n> n ):
\ LSCOPEREC's four answers for a token (bound record, used publics' record,
\ second used record when two hold the tail, flags), so the checker, tier 0 and
\ the Habu interpreter bind a spelling to the record a compiled call binds.
: BSCOPEFIND ( -- )
   10 G-POP  9 G-POP                   \ x10 = len (TOS), x9 = addr
   LSCOPEREC LABEL@ BL,
   14 G-PUSH  16 G-PUSH  17 G-PUSH  15 G-PUSH ;

: EMIT-PRIMITIVE-SECTIONS ( -- )
   EMIT-PRIMS
   s" does-patch" ['] DOESPATCH:PRIM FPRIM
   s" does-record" ['] DOES-REC:NATIVE-PRIM FPRIM
   s" namespace-record" ['] DEFWRITE:NAMESPACE-RECORD FPRIM
   s" namespace-private" ['] DEFWRITE:NAMESPACE-PRIVATE FPRIM
   s" alias-record" ['] DEFWRITE:ALIAS-RECORD FPRIM
   s" package-scope!" ['] DEFWRITE:PACKAGE-SCOPE FPRIM
   s" def-open" ['] DEFWRITE:DEF-OPEN FPRIM
   s" body-capture" ['] DEFWRITE:BODY-APPEND FPRIM
   s" trust-sig!" ['] DEFWRITE:TRUST-SIG FPRIM
   s" created-sig!" ['] DEFWRITE:CREATED-SIG FPRIM
   s" def-close" ['] DEFWRITE:DEF-CLOSE FPRIM
   s" def-abort" ['] DEFWRITE:DEF-ABORT FPRIM
   s" stack-clear" ['] DEFWRITE:STACK-CLEAR FPRIM
   s" imm-mark" ['] C-IMMEDIATE FPRIM
   s" replay-open" ['] DEFWRITE:REPLAY-OPEN FPRIM
   s" replay-close" ['] DEFWRITE:REPLAY-CLOSE FPRIM
   s" replay-widn!" ['] DEFWRITE:REPLAY-WIDN FPRIM
   s" replay-record" ['] DEFWRITE:REPLAY-RECORD FPRIM
   s" record-wid!" ['] DEFWRITE:RECORD-WID FPRIM
   s" record-rekey" ['] DEFWRITE:RECORD-REKEY FPRIM
   s" replay-private" ['] DEFWRITE:REPLAY-PRIVATE FPRIM
   s" DRAIN-PRETRUST" ['] BDRAINPRETRUST FPRIM
   s" bare-tok-imm?" ['] BTOKIMM FPRIM
   s" bare-scope-find" ['] BSCOPEFIND FPRIM
   s" scope-kind?" ['] BSCOPE-KIND FPRIM
   s" xt!" ['] RELOC-EMIT:BXTSTORE FPRIM
   s" ptr-cell-mark" ['] RELOC-EMIT:BPTRCELLMARK FPRIM
   s" scratch-cell-mark" ['] RELOC-EMIT:BSCRATCHCELLMARK FPRIM
   s" cell-mark-room" ['] RELOC-EMIT:BCELLMARKROOM FPRIM
   s" ptr-cell!" ['] RELOC-EMIT:BPTRCELLSTORE FPRIM
   s" sample-signal" ['] BSAMPLE-SIGNAL FPRIM-L
   EMIT-FP-PRIMS
   ENGINE-PRIMS:COMPLETE
   EMIT-BCAP
   EMIT-TOK
   EMIT-FLUSH
   EMIT-FIND
   WLFIND:EMIT
   EMIT-HEAD-REC
   EMIT-FIND-USED
   EMIT-SCOPE-REC
   DEFWRITE:EMIT-REPLAY-TRAP
   EMIT-HIDX
   EMIT-DEF-OCC
   EMIT-DEF-OCC-OVERLAP
   EMIT-REWIND
   EMIT-DEF-OCC-RECLAIM
   EMIT-EXITHOOK ;

: EMIT-DICTIONARY-SECTIONS ( -- )
   DOESPATCH:EMIT
   RELOC-EMIT:EMIT-MARK
   KWDATA:EMIT ;

\ [LCRASHH, LHANDLERS-END) holds the signal handlers and no code Habu code calls.
: EMIT-RUNTIME-SECTIONS ( -- )
   EMIT-GENIO-OUT
   EMIT-FAULT-REC
   EMIT-THROW-SWITCH
   EMIT-CRASH-HANDLER
   EMIT-SIGNAL-HANDLER
   EMIT-SAMPLE-ENTRY
   EMIT-TRAPH
   LHANDLERS-END LABEL@ LBL,
   EMIT-HEX
   EMIT-DIE-LINE
   EMIT-FAULT-RECORD ;

: EMIT-CODE-SECTIONS ( -- )
   EMIT-ROUTINES
   EMIT-PRIMITIVE-SECTIONS
   EMIT-DICTIONARY-SECTIONS
   EMIT-RUNTIME-SECTIONS
   EMIT-DICT ;

public

: OPEN ( -- )
   \ An emission chooses no scoped entry; a link binds entries through
   \ LINK-SCOPE-ENTRIES.
   0 LINKED-SCOPES !
   EMIT-RESET-BUILDER
   LABELS:INIT ;

: KERNEL ( -- )
   EMIT-CODE-SECTIONS ;

;package

;using
;using
;using
;using
;using
;using
