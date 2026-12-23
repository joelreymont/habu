\ boot-x64.f - the x86-64 boot's shared words, package X64BOOT: the boot's
\ registers and failure labels, the DATA cell store, the failure line, the
\ signal stub's words and its publication, the breakpoint trampolines and the
\ image entry, ENTRY,. The OS seam's boot.f
\ and src/arch/x86-64/boot.f reopen X64BOOT after it. A file that loads the
\ x86-64 seam into a private wordlist first (test/x86-64-peer-harness.f) must
\ load after this one.
require src/core/exit-status.f
require src/lib/string.f
require src/core/cell.f
require src/habu/layout.f
require src/habu/code.f
require src/os/fixed-layout.f
require src/arch/x86-64/asm.f
require src/arch/x86-64/icode.f
HB-TARGET-LINUX? [if]
   require src/os/linux-x86-64/sys.f
[then]
HB-TARGET-WINDOWS? [if]
   require src/os/windows-x86-64/sys.f
[then]

package X64BOOT
using X64ASM
using X64CODE
EXPORT CODE:START-CELL
EXPORT CODE:END-CELL

2 constant STDERR

\ The four failures the boot names, one label each per image.
variable STACK-BAD
variable REGION-BAD
variable DATA-BAD
variable OCC-BAD
variable TEXT0                       \ the stream's byte 0, which OPEN, binds

: RBASE-REG ( -- r64 ) ENGINE-GPR:X64-RBASE >R64 ;
: DSTACK-REG ( -- r64 ) ENGINE-GPR:X64-DSTACK >R64 ;

\ Boot keeps the region's alias - base in the loop index until ALIAS-DELTA,
\ stores it; no code between writes that register.
: DELTA-REG ( -- r64 ) ENGINE-GPR:X64-INDEX >R64 ;

\ Where the crash handler keeps the signal, the siginfo, the ucontext, the text
\ base and the code region's base.
: SIG-REG ( -- r64 ) R12 ;
: INFO-REG ( -- r64 ) R13 ;
: UC-REG ( -- r64 ) RBX ;
: TEXT-REG ( -- r64 ) R14 ;
: REGION-REG ( -- r64 ) R15 ;

: CELL! ( r64 n -- ) {: r:r64 off:n :}
   r RBASE-REG off MEM-OFF ASM-SINK ENC-MOV-MR ;

\ r = the runtime address of the stream's byte 0, the text content base: a
\ rip-relative lea of TEXT0 reads no code offset, so placement moves it freely.
: TEXT-BASE, ( r64 -- ) {: r:r64 :}
   r TEXT0 @ >LABEL X64CODE:LEA-REL, ;

\ A stripped program maps no region: DBASE = r15 = both code bounds = the text
\ content's end, read from DATA after DATA-INIT,; r14 = 0; r12 = 0, no alias.
: NO-CODE-REGION, ( -- )
   ENGINE-GPR:X64-CP >R64 {: cp:r64 :}
   cp RBASE-REG RBASE-CELL MEM-OFF ASM-SINK ENC-MOV-RM
   cp RBASE-REG TEXT-SIZE-CELL MEM-OFF ASM-SINK ENC-ADD-RM
   cp DBASE-CELL CELL!
   cp START-CELL CELL!
   cp END-CELL CELL!
   ENGINE-GPR:X64-NDICT >R64 ZERO-REG,
   DELTA-REG ZERO-REG, ;

\ An engine's DBASE-CELL and code bounds, stored after DATA-INIT,: r15, the
\ code's start, lies DICT-SIZE past DBASE, as CODE-REGION, left it. Clobbers rax.
: REGION-DBASE, ( -- )
   ENGINE-GPR:X64-CP >R64 {: cp:r64 :}
   RAX cp DICT-SIZE negate MEM-OFF ASM-SINK ENC-LEA
   RAX DBASE-CELL CELL!
   cp START-CELL CELL!
   RAX RAX CODE-CEILING MEM-OFF ASM-SINK ENC-LEA
   RAX END-CELL CELL! ;

: ALIAS-DELTA, ( -- ) DELTA-REG REGION-ALIAS:DELTA-CELL CELL! ;

\ An engine's definition occurrence allocation (layout.f DEF-OCC) at rax, which
\ no stripped program reads: a fresh allocation whatever DATA the image carried,
\ whose pointer DATA-INIT's caller could not have restored. The records already
\ counted, [0,NDICT), take the first numbers in order, as ARM64's EM-DEF-OCC
\ LINIT issues them: slot i+1 holds i+1, and the first cell, the last number
\ issued, holds NDICT. Without them a linked record has no selectable
\ occurrence. Clobbers rcx.
: OCC-FILL, ( -- )
   X64CODE:LBL X64CODE:LBL {: issue:label issued:label :}
   RAX DEF-OCC:PTR-CELL CELL!
   RCX ZERO-REG,
   issue X64CODE:LBL,
      RCX ENGINE-GPR:X64-NDICT >R64 ASM-SINK ENC-CMP-RR  C-AE issued JCC,
      RCX ASM-SINK ENC-INC
      RCX RAX RCX CELL 0 MEM-IDX ASM-SINK ENC-MOV-MR
      issue JMP,
   issued X64CODE:LBL,
   RCX RAX MEM-AT ASM-SINK ENC-MOV-MR ;

\ Bind a failure at the label: one write of its line, newline included, to fd 2,
\ then exit with the status. The line is readable before any region exists.
: FAIL, ( label str n -- ) {: at:label t:str rc:n :}
   X64CODE:LBL {: msg:label :}
   at X64CODE:LBL,
   X64ASM:RDI STDERR IMM64,  X64ASM:RSI msg X64CODE:MOVABS,  X64ASM:RDX t STR:LEN IMM64,  OS-WRITE,
   X64ASM:RDI rc IMM64,  OS-EXIT,
   msg t X64CODE:DATA-AFTER ;

\ Store each cell run [off][n][n cells] in [r8, rsi) at DATA-VA + off, rdi the
\ target and rcx the cells left.
: STORE-RUNS, ( -- )
   LBL LBL LBL {: more:label each:label done:label :}
   more LBL,
   R8 RSI ASM-SINK ENC-CMP-RR C-AE done JCC,
   RDI R8 MEM-AT ASM-SINK ENC-MOV-RM
   RCX R8 8 MEM-OFF ASM-SINK ENC-MOV-RM
   RAX FIXED-LAYOUT:DATA-VA IMM64,
   RDI RAX ASM-SINK ENC-ADD-RR
   R8 16 >IMM8 ASM-SINK ENC-ADD-RI8
   each LBL,
   RCX RCX ASM-SINK ENC-TEST-RR C-E more JCC,
   RAX R8 MEM-AT ASM-SINK ENC-MOV-RM
   RAX RDI MEM-AT ASM-SINK ENC-MOV-MR
   R8 8 >IMM8 ASM-SINK ENC-ADD-RI8
   RDI 8 >IMM8 ASM-SINK ENC-ADD-RI8
   RCX ASM-SINK ENC-DEC
   each JMP,
   done LBL, ;

\ The width of the stub's one write: small enough that a pipe takes it whole.
4 constant SIGNO-BYTES

\ The absolute address of the main DATA's word at offset off. DATA is placed at
\ DATA-VA and DATA-REGION, rejects a boot the OS placed elsewhere, so this one
\ address names the same word for the life of the process, whatever task runs.
: ABI-WORD-VA ( n -- n ) FIXED-LAYOUT:DATA-VA + ;

: FD-WORD-VA ( -- n ) SIGNAL-ABI:FD-CELL ABI-WORD-VA ;

\ rax = the in-flight word's address; rcx's n is added to it, locked.
: FLIGHT-ADD, ( n -- ) {: n:n :}
   RAX SIGNAL-ABI:FLIGHT-CELL ABI-WORD-VA IMM64,
   RCX n >IMM32 ASM-SINK ENC-MOV-RI32
   RCX RAX MEM-AT ASM-SINK ENC-LOCK-XADD-MR ;

\ Publish the stub bound at the label and the fd word's address, so a program
\ installs and arms the stub without spelling either.
: PUBLISH-STUB, ( label -- ) {: stub:label :}
   RAX stub MOVABS,  RAX SIGNAL-ABI:STUB-CELL CELL!
   RAX FD-WORD-VA IMM64,  RAX SIGNAL-ABI:FD-PTR-CELL CELL! ;

public

\ The fault entry's label, the twin of crash.f LFAULTREC: OPEN, makes it;
\ X64KERNEL:CONTROL, binds it to a THROW,.
variable LFAULTREC

\ The length of a throw entry's record opening, push rbp then mov rbp, rsp.
4 constant ENTRY-OPEN-BYTES

\ A throw's switch to its catcher, [LSWITCH, LSWITCHED), finds the catcher's
\ rip and rbp in these registers; a sample there reads them.
variable LSWITCH  variable LSWITCHED
: SWITCH-PC ( -- r64 ) RSI ;
: SWITCH-FP ( -- r64 ) R8 ;

private

\ The persistent breakpoints' trampolines, int3 at the live code's start, their
\ address in BPTRAMP-CELL; CP starts after them.
: TRAMPOLINES, ( -- )
   ENGINE-GPR:X64-CP >R64 {: cp:r64 :}
   cp BPTRAMP-CELL CELL!
   RDI cp ASM-SINK ENC-MOV-RR
   RDI RBASE-REG REGION-ALIAS:DELTA-CELL MEM-OFF ASM-SINK ENC-ADD-RM
   RAX $CCCCCCCCCCCCCCCC IMM64,
   BREAKPOINT:BYTES 0 ?do RAX RDI i MEM-OFF ASM-SINK ENC-MOV-MR CELL +loop
   cp cp BREAKPOINT:BYTES MEM-OFF ASM-SINK ENC-LEA ;

public

\ The label of the routine that runs the exit actions, called with the exit
\ code in rdi; X64KERNEL:HELPERS, makes it and emits the routine.
variable LEXITHOOK

\ A full engine's MAIN runs a saved application before routing stdin or the
\ terminal. An image without MAIN can run APP-ENTRY directly. A word that
\ returns exits successfully, while an image with neither entry is broken.
\ The frame record chain starts at the entry's call, at rbp 0, whatever the
\ loader left in rbp. The label ends the code, before its text.
: ENTRY, ( label -- ) {: end:label :}
   X64CODE:LBL X64CODE:LBL {: go:label none:label :}
   RAX RBASE-REG ENGINE-MAIN:XT-CELL MEM-OFF ASM-SINK ENC-MOV-RM
   RAX RAX ASM-SINK ENC-TEST-RR  C-NE go JCC,
   RAX RBASE-REG APP-ENTRY:XT-CELL MEM-OFF ASM-SINK ENC-MOV-RM
   RAX RAX ASM-SINK ENC-TEST-RR  C-E none JCC,
   go X64CODE:LBL,
   ENGINE-GPR:X64-FRAME >R64 ZERO-REG,
   RAX ASM-SINK ENC-CALL-REG
   RDI ZERO-REG,  LEXITHOOK @ >LABEL CALL,
   OS-EXIT,
   none S\" hb: no entry\n" EXIT-STATUS:DISPATCH-UNSET FAIL,
   end X64CODE:LBL,  X64CODE:DATA-AFTER, ;

;using
;using
;package
