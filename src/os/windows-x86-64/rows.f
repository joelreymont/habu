\ rows.f - the windows-x86-64 seam's OS row groups, package X64KERNEL.
\
\ env-match compares two names as Windows finds a variable: both converted
\ from UTF-8 by MultiByteToWideChar into one scratch mapping of two bytes per
\ name byte, the entry's name first, then CompareStringOrdinal ignoring case.
\ A query that is not UTF-8 converts to nothing and names no variable.
require src/core/exit-status.f
require src/habu/layout.f
require src/habu/task-abi.f
require src/habu/primitive-registry.f
require src/habu/crash-x64.f
require src/arch/x86-64/asm.f
require src/arch/x86-64/icode.f
require src/arch/x86-64/rt.f
require src/os/windows-x86-64/sys.f
require src/habu/kernel-x64.f

package X64KERNEL
using X64ASM
using X64CODE
using X64RT

8 constant MB-ERR-INVALID-CHARS
2 constant CSTR-EQUAL
$3D constant EQUALS-BYTE
\ A NAME=value variable holds at most 32767 UTF-16 units, each at most three
\ UTF-8 bytes: a longer query names none, and every count fits an int.
98301 constant NAME-MOST
1000000000 constant NS-PER-S
\ FILETIME counts 100 ns ticks from 1601; 1970 is this many seconds later.
10000000 constant TICKS-PER-S
11644473600 constant S-1601-TO-1970
109 constant ERROR-BROKEN-PIPE
\ ReadFile counts in a DWORD; a longer request reads at most this, as Linux's
\ read caps a request near 2^31.
$7FFFFFFF constant READ-MOST
4 constant ARG-REGS                        \ rcx, rdx, r8, r9; xmm0-3

\ r8 = the length of the name in the entry at rdi; an entry with no `=` past
\ index 0 jumps to `miss`. Clobbers rax.
: ENTRY-NAME-LEN, ( label -- ) {: miss:label :}
   X64CODE:LBL {: scan:label :}
   R8 ZERO-REG,
   scan X64CODE:LBL,
   RAX RDI R8 1 0 MEM-IDX ASM-SINK ENC-MOVZX-8-RM
   RAX RAX ASM-SINK ENC-TEST-RR  C-E miss JCC,
   R8 ASM-SINK ENC-INC
   R8 1 >IMM8 ASM-SINK ENC-CMP-RI8  C-E scan JCC,
   RAX EQUALS-BYTE >IMM8 ASM-SINK ENC-CMP-RI8  C-NE scan JCC,
   R8 ASM-SINK ENC-DEC ;

\ rax = the units MultiByteToWideChar writes at dst for the len bytes at src,
\ with room for len units; 0 when the bytes are not UTF-8.
: TO-UTF16, ( r64 r64 r64 -- ) {: src:r64 len:r64 dst:r64 :}
   len ASM-SINK ENC-PUSH  dst ASM-SINK ENC-PUSH
   len ASM-SINK ENC-PUSH  src ASM-SINK ENC-PUSH
   MB-ERR-INVALID-CHARS PUSH-IMM,  CP-UTF8 PUSH-IMM,
   s" MultiByteToWideChar" 6 WIN-CALL,
   0 >R32 0 >R32 ASM-SINK ENC-MOV32-RR ;

\ rax = the query's units in the scratch at r9, past the name's r8 units.
: QUERY-AT, ( -- )  RAX R9 R8 2 0 MEM-IDX ASM-SINK ENC-LEA ;

\ r9 = a scratch mapping of 2 * (r8 + rdx) bytes; rsi moves to r10. A failed
\ mapping dies.
: SCRATCH, ( -- )
   X64CODE:LBL X64CODE:LBL {: failed:label done:label :}
   R10 RSI ASM-SINK ENC-MOV-RR
   RSI RDX R8 1 0 MEM-IDX ASM-SINK ENC-LEA
   RSI RSI ASM-SINK ENC-ADD-RR
   MAP-ANON,  C-B failed JCC,
   R9 RAX ASM-SINK ENC-MOV-RR  done JMP,
   failed X64CODE:LBL,
   s" hb: mapping an environment name's scratch failed"
   EXIT-STATUS:SYSTEM X64CRASH:DIE-LINE,
   done X64CODE:LBL, ;

\ rdx = r8 + 1 when the name at r9, rdi units, equals the query after it,
\ r10 units, ignoring case; else -1.
: NAMES-EQUAL, ( -- )
   1 PUSH-IMM,  R10 ASM-SINK ENC-PUSH
   QUERY-AT,  RAX ASM-SINK ENC-PUSH
   RDI ASM-SINK ENC-PUSH  R9 ASM-SINK ENC-PUSH
   s" CompareStringOrdinal" 5 WIN-CALL,
   0 >R32 0 >R32 ASM-SINK ENC-MOV32-RR
   RDX R8 1 MEM-OFF ASM-SINK ENC-LEA
   RCX -1 >IMM32 ASM-SINK ENC-MOV-RI32
   RAX CSTR-EQUAL >IMM8 ASM-SINK ENC-CMP-RI8
   C-NE RDX RCX ASM-SINK ENC-CMOVCC ;

\ ( entry query -- n ). Between the calls rdi holds the entry, then the
\ name's units; r10 the query, then its units.
: ENV-MATCH-ROW ( -- )
   X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL
   {: miss:label differ:label free:label done:label :}
   RDX POP,  RSI POP,  RDI POP,
   RDX NAME-MOST >IMM32 ASM-SINK ENC-CMP-RI32  C-A miss JCC,
   miss ENTRY-NAME-LEN,
   SCRATCH,
   RDI R8 R9 TO-UTF16,
   RAX RAX ASM-SINK ENC-TEST-RR  C-E differ JCC,
   RDI RAX ASM-SINK ENC-MOV-RR
   QUERY-AT,  R10 RDX RAX TO-UTF16,
   RAX RAX ASM-SINK ENC-TEST-RR  C-E differ JCC,
   R10 RAX ASM-SINK ENC-MOV-RR
   NAMES-EQUAL,  free JMP,
   differ X64CODE:LBL,
   RDX -1 >IMM32 ASM-SINK ENC-MOV-RI32
   free X64CODE:LBL,
   RDI R9 ASM-SINK ENC-MOV-RR  UNMAP,  done JMP,
   miss X64CODE:LBL,
   RDX -1 >IMM32 ASM-SINK ENC-MOV-RI32
   done X64CODE:LBL,
   RDX PUSH, ;

\ rax = the cell KERNEL32 function `name` fills through its one argument, a
\ pointer to a machine-stack cell.
: QUERY-CELL, ( str -- ) {: name:str :}
   0 PUSH-IMM,  RCX RSP ASM-SINK ENC-MOV-RR  RCX ASM-SINK ENC-PUSH
   name 1 WIN-CALL,
   RAX ASM-SINK ENC-POP ;

\ ( -- ns ) The performance counter in nanoseconds: count * 10^9 / frequency
\ through rdx:rax, whose quotient fits 64 bits for 584 years of uptime.
\ Neither query fails on Windows XP or later.
: MONO-ROW ( -- )
   s" QueryPerformanceFrequency" QUERY-CELL,  RAX ASM-SINK ENC-PUSH
   s" QueryPerformanceCounter" QUERY-CELL,
   RCX NS-PER-S IMM32,  RCX ASM-SINK ENC-MUL
   RCX ASM-SINK ENC-POP  RCX ASM-SINK ENC-DIV
   RAX PUSH, ;

\ ( -- seconds ) The system time in whole seconds since 1970, floored as
\ gettimeofday's seconds are: ticks / 10^7 from 1601, then shifted to 1970.
: EPOCH-ROW ( -- )
   s" GetSystemTimeAsFileTime" QUERY-CELL,
   RDX ZERO-REG,  RCX TICKS-PER-S IMM32,  RCX ASM-SINK ENC-DIV
   RCX S-1601-TO-1970 IMM64,  RAX RCX ASM-SINK ENC-SUB-RR
   RAX PUSH, ;

\ ( -- pid ) GetCurrentProcessId answers a DWORD.
: GETPID-ROW ( -- )
   s" GetCurrentProcessId" 0 WIN-CALL,
   0 >R32 0 >R32 ASM-SINK ENC-MOV32-RR
   RAX PUSH, ;

\ ( fd addr len -- n ) ReadFile into addr; its BOOL and count are 32 bits wide.
\ A pipe whose writer closed fails with ERROR_BROKEN_PIPE: end of file, 0, as
\ success with no bytes is. Any other failure is -EIO.
: READ-ROW ( -- )
   X64CODE:LBL {: done:label :}
   RDX POP, RSI POP, RDI POP,
   STD-HANDLE,
   RCX READ-MOST IMM32,
   RDX RCX ASM-SINK ENC-CMP-RR  C-A RDX RCX ASM-SINK ENC-CMOVCC
   RAX ASM-SINK ENC-PUSH                          \ the read cell
   RCX RSP ASM-SINK ENC-MOV-RR
   11 >R32 11 >R32 ASM-SINK ENC-XOR32-RR
   R11 ASM-SINK ENC-PUSH  RCX ASM-SINK ENC-PUSH
   RDX ASM-SINK ENC-PUSH  RSI ASM-SINK ENC-PUSH  RAX ASM-SINK ENC-PUSH
   s" ReadFile" 5 WIN-CALL,
   1 >R32 0 >R32 ASM-SINK ENC-MOV32-RR
   0 >R32 RSP MEM-AT ASM-SINK ENC-MOV32-RM
   R11 ASM-SINK ENC-POP
   RCX RCX ASM-SINK ENC-TEST-RR  C-NE done JCC,
   s" GetLastError" 0 WIN-CALL,
   0 >R32 0 >R32 ASM-SINK ENC-MOV32-RR
   RCX ZERO-REG,
   R11 -5 >IMM32 ASM-SINK ENC-MOV-RI32           \ -EIO
   RAX ERROR-BROKEN-PIPE >IMM8 ASM-SINK ENC-CMP-RI8
   C-NE RCX R11 ASM-SINK ENC-CMOVCC
   RAX RCX ASM-SINK ENC-MOV-RR
   done X64CODE:LBL,
   RCX -4096 >IMM32 ASM-SINK ENC-MOV-RI32
   RCX RAX ASM-SINK ENC-CMP-RR
   FS-SYS-PUSH ;

public

\ The Windows seam answers only these rows, the FFI rows and task-entry; a
\ reached call to any other row is the link's E-LINK-FOREIGN-WORD.
: SYSCALLS, ( -- )
   s" read" [: READ-ROW ;] PRIM
   s" write" [: RDX POP, RSI POP, RDI POP,  OS-WRITE, FS-SYS-PUSH ;] PRIM
   s" map-anon" [: MAP-ANON-ROW ;] PRIM
   s" munmap" [: MUNMAP-ROW ;] PRIM
   s" mremap" [: MREMAP-ROW ;] PRIM
   s" env-match" [: ENV-MATCH-ROW ;] PRIM
   s" epoch-seconds" [: EPOCH-ROW ;] PRIM
   s" mono-ns" [: MONO-ROW ;] PRIM
   s" getpid" [: GETPID-ROW ;] PRIM ;

private

\ With rax argument 1's address and r10 the function: call it under the
\ Microsoft convention with n argument cells, push the answer.
: FFI-CALL, ( n -- ) {: n:n :}
   n WIN-FRAME,  R10 ASM-SINK ENC-CALL-REG  n WIN-UNFRAME,  RAX PUSH, ;

\ ffi-call-n ( argbuf nargs fn -- ret ): argbuf's eight cells, whatever nargs
\ is.
: FFI-CALL-N-BODY ( -- )
   R10 POP,  DROP,  RAX POP,  8 FFI-CALL, ;

\ ffi-call-k ( x1 .. xk fn -- n ), k from 0 to 8: x1, the deepest cell, is
\ argument 1.
: FFI-CALL-K-BODY ( n -- ) {: k:n :}
   R10 POP,
   k 0 > if  DSP k CELL * >IMM8 ASM-SINK ENC-SUB-RI8  then
   RAX DSP ASM-SINK ENC-MOV-RR
   k FFI-CALL, ;

\ ffi-call-abi(-r) ( argbuf fpbuf stackbuf nstack fn -- n|r ): argument k < 4
\ is argbuf[k] in rcx, rdx, r8 or r9 and fpbuf[k] in xmm0-3, the callee
\ reading the one its type names; the stack above the home space takes
\ max(nstack, 0) stackbuf cells in order. rdi holds the entry rsp across the
\ call, as the callee keeps it.
: FFI-CALL-ABI-BODY ( -- )
   X64CODE:LBL X64CODE:LBL X64CODE:LBL {: counted:label next:label copied:label :}
   R10 POP,  R11 POP,  RSI POP,  RDX POP,  RAX POP,
   R11 R11 ASM-SINK ENC-TEST-RR  C-GE counted JCC,
   R11 ZERO-REG,
   counted X64CODE:LBL,
   RDI RSP ASM-SINK ENC-MOV-RR
   RCX R11 ASM-SINK ENC-MOV-RR  RCX 3 >IMM8 ASM-SINK ENC-SHL-RI8
   RSP RCX ASM-SINK ENC-SUB-RR
   RSP 32 >IMM8 ASM-SINK ENC-SUB-RI8
   RSP -16 >IMM8 ASM-SINK ENC-AND-RI8
   next X64CODE:LBL,
   R11 R11 ASM-SINK ENC-TEST-RR  C-E copied JCC,
   R11 ASM-SINK ENC-DEC
   RCX RSI R11 8 0 MEM-IDX ASM-SINK ENC-MOV-RM
   RCX RSP R11 8 32 MEM-IDX ASM-SINK ENC-MOV-MR
   next JMP,
   copied X64CODE:LBL,
   ARG-REGS 0 ?do  i >XMM RDX i CELL * MEM-OFF ASM-SINK ENC-MOVSD-RM  loop
   RCX RAX 0 MEM-OFF ASM-SINK ENC-MOV-RM
   RDX RAX 8 MEM-OFF ASM-SINK ENC-MOV-RM
   R8 RAX 16 MEM-OFF ASM-SINK ENC-MOV-RM
   R9 RAX 24 MEM-OFF ASM-SINK ENC-MOV-RM
   R10 ASM-SINK ENC-CALL-REG
   RSP RDI ASM-SINK ENC-MOV-RR ;

\ The Microsoft x64 twin of linux-x86-64/rows.f TASK-ENTRY,: a thread start
\ routine whose one argument, in rcx, is the TASK-ABI descriptor. The callee
\ keeps rbx rbp rdi rsi r12-r15 and xmm6-xmm15: the VM's six registers, rdi
\ and rsi, which Habu code uses as scratch, and xmm6-xmm15, which row
\ sha256-blocks writes, are saved. No alternate stack is registered: a fault
\ reaches the vectored exception handler. As on Linux it writes the TCB
\ address into the task's region and, once the body returns, DONE into the
\ status through xchg's release; never RUNNING, which TASK:ACTIVATE stores
\ before the thread starts.
: SAVE-VM, ( -- )
   RSI ASM-SINK ENC-PUSH  RDI ASM-SINK ENC-PUSH
   INDEX-REG ASM-SINK ENC-PUSH  DATA-REG ASM-SINK ENC-PUSH  DSP ASM-SINK ENC-PUSH
   DBASE-REG ASM-SINK ENC-PUSH  NDICT-REG ASM-SINK ENC-PUSH  CP-REG ASM-SINK ENC-PUSH ;
: RESTORE-VM, ( -- )
   CP-REG ASM-SINK ENC-POP  NDICT-REG ASM-SINK ENC-POP  DBASE-REG ASM-SINK ENC-POP
   DSP ASM-SINK ENC-POP  DATA-REG ASM-SINK ENC-POP  INDEX-REG ASM-SINK ENC-POP
   RDI ASM-SINK ENC-POP  RSI ASM-SINK ENC-POP ;

6 constant XMM-KEPT                      \ the first callee-kept register
10 constant XMM-KEPT-N

: XMM-SLOT ( n -- xmm mem )
   dup XMM-KEPT + >XMM  RSP rot XMM-BYTES * MEM-OFF ;

: SAVE-XMM, ( -- )
   RSP XMM-KEPT-N XMM-BYTES * >IMM32 ASM-SINK ENC-SUB-RI32
   XMM-KEPT-N 0 ?do  i XMM-SLOT ASM-SINK ENC-MOVDQU-MR  loop ;

: RESTORE-XMM, ( -- )
   XMM-KEPT-N 0 ?do  i XMM-SLOT ASM-SINK ENC-MOVDQU-RM  loop
   RSP XMM-KEPT-N XMM-BYTES * >IMM32 ASM-SINK ENC-ADD-RI32 ;

\ The eight pushes and the ten saved xmm registers leave rsp 8 off the 16-byte
\ alignment, as Linux's six pushes do; WIN-FRAME, aligns rsp before any call
\ out.
: TASK-ENTRY, ( -- )
   SAVE-VM,  SAVE-XMM,
   DATA-REG RCX TASK-ABI:REGION-OFF MOV-LOAD,
   DSP RCX TASK-ABI:STACK-OFF MOV-LOAD,
   DBASE-REG RCX TASK-ABI:DBASE-OFF MOV-LOAD,
   NDICT-REG RCX TASK-ABI:NDICT-OFF MOV-LOAD,
   CP-REG RCX TASK-ABI:CP-OFF MOV-LOAD,
   RCX DATA-REG TASK-TCB-CELL MOV-STORE,
   RAX RCX TASK-ABI:XT-OFF MOV-LOAD,
   CODE-SYNC,  RAX ASM-SINK ENC-CALL-REG
   RCX DATA-REG TASK-TCB-CELL MOV-LOAD,
   RAX TASK-ABI:DONE IMM32,
   RAX RCX TASK-ABI:STATUS-OFF MEM-OFF ASM-SINK ENC-XCHG-MR
   RAX ZERO-REG,
   RESTORE-XMM,  RESTORE-VM,
   RET, ;

\ task-entry ( -- n ): push the entry's address and jump over it, so the entry
\ lies inside the row's record.
: TASK-ENTRY-BODY ( -- )
   X64CODE:LBL X64CODE:LBL {: entry:label done:label :}
   RAX entry MOVABS,  RAX PUSH,  done JMP,
   entry X64CODE:LBL,  TASK-ENTRY,
   done X64CODE:LBL, ;

public

: FFI, ( -- )
   s" dlopen-entry" [: s" LoadLibraryW" IMPORT-ADDR, RAX PUSH, ;] PRIM
   s" dlsym-entry" [: s" GetProcAddress" IMPORT-ADDR, RAX PUSH, ;] PRIM
   s" ffi-call-n" [: FFI-CALL-N-BODY ;] PRIM
   s" ffi-call-0" [: 0 FFI-CALL-K-BODY ;] PRIM
   s" ffi-call-1" [: 1 FFI-CALL-K-BODY ;] PRIM
   s" ffi-call-2" [: 2 FFI-CALL-K-BODY ;] PRIM
   s" ffi-call-3" [: 3 FFI-CALL-K-BODY ;] PRIM
   s" ffi-call-4" [: 4 FFI-CALL-K-BODY ;] PRIM
   s" ffi-call-5" [: 5 FFI-CALL-K-BODY ;] PRIM
   s" ffi-call-6" [: 6 FFI-CALL-K-BODY ;] PRIM
   s" ffi-call-7" [: 7 FFI-CALL-K-BODY ;] PRIM
   s" ffi-call-8" [: 8 FFI-CALL-K-BODY ;] PRIM
   s" ffi-call-abi" [: FFI-CALL-ABI-BODY  RAX PUSH, ;] PRIM
   s" ffi-call-abi-r"
      [: FFI-CALL-ABI-BODY  RAX XMM0 ASM-SINK ENC-MOVQ-RX  RAX PUSH, ;] PRIM ;
: TASK, ( -- )
   s" task-entry" [: TASK-ENTRY-BODY ;] PRIM ;
: PROFILER, ( -- ) ;

;using
;using
;using
;package
