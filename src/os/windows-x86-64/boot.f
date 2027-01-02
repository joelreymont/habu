\ boot.f - the windows-x86-64 seam's boot words, package X64BOOT: the VM
\ stacks, the DATA window, the commit of its static data and its fill from the
\ PE carrier, the argument and environment vectors, the vectored exception
\ handler, which commits DATA's other pages on first touch and gives any other
\ exception crash.f's rows, the console stop stub, and an engine's code region.
\
\ Windows never overcommits, so DATA is reserved whole at DATA-VA. A KERNEL32
\ call that reaches an uncommitted page in kernel mode (ReadFile, WriteFile)
\ fails with ERROR_NOACCESS, and no handler runs, so start-up commits the
\ static data, main's task-variable area and the image's records, and `allot`
\ the bytes it hands out. The handler commits any other page when code first
\ touches it.
\
\ ARGS, builds what the Linux kernel hands a process from one UTF-16 command
\ line and one block of NAME=value strings, both converted to WTF-8 by
\ TO-WTF8, into one MAP-ANON, block: argv's na + 1 cells, the line's
\ na bytes, envp's ne + 3 cells, the environment's ne bytes, then the
\ `executable_path=` string macOS's kernel lays past envp's null, whose
\ address and a null take envp's last two cells. Every argument and
\ variable takes a byte of input, so the cell counts bound them. The line is
\ split in place, in one pass, by the C runtime's rules, which never write more
\ than they have read; three phases, with a quoted flag and a backslash count:
\ - PROGRAM, argument 0: a quote flips quoted; a blank outside quotes ends it;
\   any other byte, a backslash too, is written.
\ - GAP: blanks are passed; any other byte opens an argument, quoted off.
\ - ARGUMENT: a backslash is counted. A quote writes half the count; after an
\   odd count the quote is written; after an even one, inside quotes a doubled
\   quote writes one quote, else quoted flips. Any other byte writes the count,
\   then a blank outside quotes ends the argument and any other byte is written.
\ A NUL ends the line in every phase.
HB-TARGET-WINDOWS? HB-TARGET-X86-64? and ?TARGET
require src/core/exit-status.f
require src/habu/layout.f
require src/habu/stack-abi.f
require src/habu/crash-x64.f
require src/habu/primitive-registry.f
require src/arch/x86-64/asm.f
require src/arch/x86-64/icode.f
require src/os/windows-x86-64/sys.f
require src/os/windows/pe.f
require src/os/fixed-layout.f
require src/habu/boot-x64.f
require src/os/windows-x86-64/fault-frame.f
require src/arch/x86-64/fault.f

package X64BOOT
using X64ASM
using X64CODE

\ One commit's bytes.
$1000 constant COMMIT-BYTES

\ The commit-on-touch handler's label, which DATA-REGION, makes and registers
\ and FAULT-STUBS, binds.
variable DATA-FAULT

\ The unhandled-exception filter's label, which DATA-REGION, makes and
\ registers and FAULT-STUBS, binds.
variable CRASH-FILTER

public
\ The frame handler's label, which FAULT-STUBS, makes and binds and the PE
\ exception table names.
variable FRAME-HANDLER
private

\ The label of the line an out-of-memory start dies with, which ARGS, makes
\ and FAULT-STUBS, binds.
variable ARGS-BAD

\ The label of the line a failed QueryFullProcessImageNameW dies with, which
\ ARGS, makes and FAULT-STUBS, binds.
variable IMAGE-BAD

\ The label of the line a failed commit of the static data dies with, which
\ DATA-FILL, makes and FAULT-STUBS, binds.
variable COMMIT-BAD

\ The label of the line a failed commit of main's task-variable area dies with,
\ which AREA-COMMIT, makes and FAULT-STUBS, binds.
variable AREA-BAD

: STACK-BAD$ ( -- str )
   s" hb: reserving and committing a guarded VM stack failed; its size in bytes:" ;
: DATA-BAD$ ( -- str )
   s" hb: reserving the fixed data region at its address failed; its size in bytes:" ;
: ARGS-BAD$ ( -- str )
   s" hb: reading the arguments and environment failed: Windows is out of memory" ;
: REGION-BAD$ ( -- str )
   s" hb: creating or mapping the code region's section failed; its size in bytes:" ;
: IMAGE-BAD$ ( -- str )
   s" hb: QueryFullProcessImageNameW could not name the running program" ;

\ dst = cap read/write bytes with a no-access page each side; either failure
\ reaches bad with rsi = the reserved size. Clobbers rax, rcx, rsi, rdi, r11.
: MAP-STACK, ( n r64 label -- ) {: cap:n dst:r64 bad:label :}
   cap STACK-ABI:PAGE-BYTES 3 * + {: span:n :}
   span MAP-RESERVE,
   RSI span IMM64,
   C-B bad JCC,
   RDI RAX STACK-ABI:PAGE-BYTES 2 * 1- MEM-OFF ASM-SINK ENC-LEA
   RDI STACK-ABI:PAGE-BYTES negate >IMM32 ASM-SINK ENC-AND-RI32
   cap MAP-COMMIT,
   RAX RDI ASM-SINK ENC-CMP-RR  C-NE bad JCC,
   dst RDI ASM-SINK ENC-MOV-RR ;

\ rax = rdi = DATA, reserved at DATA-VA, and its commit-on-touch handler
\ registered first in line before code touches DATA. Clobbers rcx and r11.
: DATA-REGION, ( -- )
   X64CODE:LBL DATA-FAULT !  X64CODE:LBL CRASH-FILTER !
   PAGE-READWRITE PUSH-IMM,  MEM-RESERVE PUSH-IMM,
   FIXED-LAYOUT:DATA-SIZE PUSH-IMM,  FIXED-LAYOUT:DATA-VA PUSH-IMM,
   s" VirtualAlloc" 4 WIN-CALL,
   RDI FIXED-LAYOUT:DATA-VA IMM64,
   RAX RDI ASM-SINK ENC-CMP-RR  C-NE DATA-BAD @ >LABEL JCC,
   RAX DATA-FAULT @ >LABEL MOVABS,  RAX ASM-SINK ENC-PUSH  1 PUSH-IMM,
   s" AddVectoredExceptionHandler" 2 WIN-CALL,
   RAX CRASH-FILTER @ >LABEL MOVABS,  RAX ASM-SINK ENC-PUSH
   s" SetUnhandledExceptionFilter" 1 WIN-CALL,
   RAX RDI ASM-SINK ENC-MOV-RR ;

\ rax = the carrier's first byte: the image base plus .data's RVA, the u32 at
\ header offset PE:CARRIER-RVA-OFF.
: CARRIER-BASE, ( -- )
   0 >R32 FIXED-LAYOUT:IMAGE-VA >IMM32 ASM-SINK ENC-MOV32-RI32
   0 >R32 RAX PE:CARRIER-RVA-OFF MEM-OFF ASM-SINK ENC-MOV32-RM
   RAX FIXED-LAYOUT:IMAGE-VA >IMM32 ASM-SINK ENC-ADD-RI32 ;

\ Commits main's task-variable area, from the DP ceiling the link wrote,
\ rounded down to a page, to DATA + DP-CEILING-OFF, where the area ends: a
\ KERNEL32 call may write into a variable before code touches it. Commits
\ nothing while the ceiling is that end; rsi = the bytes at AREA-BAD.
: AREA-COMMIT, ( -- )
   LBL {: done:label :}
   LBL AREA-BAD !
   RDI FIXED-LAYOUT:DATA-VA IMM64,
   RDI RDI BOOT:DP-CEILING-CELL MEM-OFF ASM-SINK ENC-MOV-RM
   RSI FIXED-LAYOUT:DATA-VA FIXED-LAYOUT:DATA-SIZE DICT-AT + IMM64,
   RSI RDI ASM-SINK ENC-CMP-RR  C-BE done JCC,
   RDI COMMIT-BYTES negate >IMM32 ASM-SINK ENC-AND-RI32
   RSI RDI ASM-SINK ENC-SUB-RR
   PAGE-READWRITE PUSH-IMM,  MEM-COMMIT PUSH-IMM,
   RSI ASM-SINK ENC-PUSH  RDI ASM-SINK ENC-PUSH  ALLOC,
   C-B AREA-BAD @ >LABEL JCC,
   done LBL, ;

\ Commits the rsi bytes of DATA at rdi in one call, where the handler would take
\ an exception for each page. A failure is left to the handler, whose line names
\ it. Clobbers rax, rcx and r11.
: DATA-COMMIT, ( -- )
   PAGE-READWRITE PUSH-IMM,  MEM-COMMIT PUSH-IMM,
   RSI ASM-SINK ENC-PUSH  RDI ASM-SINK ENC-PUSH  ALLOC, ;

\ Commits DATA up to the table's last cell, rsi = it at COMMIT-BAD; then stores
\ the cell runs the record [from][to] before it names, and the page runs, and
\ commits main's task-variable area.
: DATA-FILL, ( label label -- )
   {: first:label last:label :}
   LBL LBL {: more:label done:label :}
   LBL COMMIT-BAD !
   R9 last MOVABS,
   RSI R9 -8 MEM-OFF ASM-SINK ENC-MOV-RM
   RDI FIXED-LAYOUT:DATA-VA IMM64,
   PAGE-READWRITE PUSH-IMM,  MEM-COMMIT PUSH-IMM,
   RSI ASM-SINK ENC-PUSH  RDI ASM-SINK ENC-PUSH  ALLOC,
   C-B COMMIT-BAD @ >LABEL JCC,
   R8 R9 -24 MEM-OFF ASM-SINK ENC-MOV-RM
   RSI R9 -16 MEM-OFF ASM-SINK ENC-MOV-RM
   CARRIER-BASE,
   R8 RAX ASM-SINK ENC-ADD-RR
   RSI RAX ASM-SINK ENC-ADD-RR
   STORE-RUNS,
   CARRIER-BASE,
   RSI RAX ASM-SINK ENC-MOV-RR
   R9 first MOVABS,
   more LBL,
   RAX last MOVABS,
   RAX 24 >IMM8 ASM-SINK ENC-SUB-RI8
   R9 RAX ASM-SINK ENC-CMP-RR C-AE done JCC,
   RDI R9 MEM-AT ASM-SINK ENC-MOV-RM
   RCX R9 8 MEM-OFF ASM-SINK ENC-MOV-RM
   RAX FIXED-LAYOUT:DATA-VA IMM64,
   RDI RAX ASM-SINK ENC-ADD-RR
   ASM-SINK ENC-REP-MOVSB
   R9 16 >IMM8 ASM-SINK ENC-ADD-RI8
   more JMP,
   done LBL,
   AREA-COMMIT, ;

\ Nothing: DATA-REGION, registered the handler, which a page neither start-up
\ nor `allot` commits needs.
: INSTALL-CRASH, ( label label -- ) 2drop ;

\ The console events a HandlerRoutine receives, and the signals they stand for.
0 constant CTRL-C-EVENT
1 constant CTRL-BREAK-EVENT
2 constant CTRL-CLOSE-EVENT
5 constant CTRL-LOGOFF-EVENT
6 constant CTRL-SHUTDOWN-EVENT
2 constant SIGINT
15 constant SIGTERM

\ Binds the console stop stub at the first label and its `ret` at the second: a
\ Win64 HandlerRoutine, event in ecx and BOOL in eax, that runs no Habu code.
: SIGNAL-STUB, ( label label -- ) {: at:label last:label :}
   LBL LBL LBL {: mapped:label pass:label deny:label :}
   at LBL,
   1 >R32 1 >R32 ASM-SINK ENC-MOV32-RR             \ the DWORD, zero-extended
   RDX SIGINT IMM32,
   RCX CTRL-C-EVENT >IMM8 ASM-SINK ENC-CMP-RI8  C-E mapped JCC,
   RDX SIGTERM IMM32,
   RCX CTRL-BREAK-EVENT >IMM8 ASM-SINK ENC-CMP-RI8  C-E mapped JCC,
   RCX CTRL-CLOSE-EVENT >IMM8 ASM-SINK ENC-CMP-RI8  C-E mapped JCC,
   RCX CTRL-LOGOFF-EVENT >IMM8 ASM-SINK ENC-CMP-RI8  C-E mapped JCC,
   RCX CTRL-SHUTDOWN-EVENT >IMM8 ASM-SINK ENC-CMP-RI8  C-E mapped JCC,
   deny JMP,
   mapped LBL,
   R8 RCX ASM-SINK ENC-MOV-RR       \ r8 the event, rdx the signal
   1 FLIGHT-ADD,                    \ locked: the loads below follow it
   \ The words by absolute address: r13 is no task's DATA.
   RAX SIGNAL-ABI:STUBBED-CELL ABI-WORD-VA IMM64,
   R9 RAX MEM-AT ASM-SINK ENC-MOV-RM
   RCX RDX ASM-SINK ENC-MOV-RR  RCX ASM-SINK ENC-DEC
   R9 ASM-SINK ENC-SHR-CL
   R9 1 >IMM8 ASM-SINK ENC-AND-RI8  C-E pass JCC,  \ not STUBBED
   RAX FD-WORD-VA IMM64,
   R9 RAX MEM-AT ASM-SINK ENC-MOV-RM
   R9 R9 ASM-SINK ENC-TEST-RR  C-E pass JCC,       \ disarmed
   RDX ASM-SINK ENC-PUSH                           \ the number
   RDX ASM-SINK ENC-PUSH                           \ the written DWORD
   R11 RSP ASM-SINK ENC-MOV-RR
   0 PUSH-IMM,  R11 ASM-SINK ENC-PUSH  SIGNO-BYTES PUSH-IMM,
   R11 8 >IMM8 ASM-SINK ENC-ADD-RI8  R11 ASM-SINK ENC-PUSH
   R9 ASM-SINK ENC-PUSH
   \ The pipe is PIPE_NOWAIT: a full one drops the number, as on POSIX.
   s" WriteFile" 5 WIN-CALL,
   RSP RSP 16 MEM-OFF ASM-SINK ENC-LEA
   -1 FLIGHT-ADD,
   RAX 1 IMM32,
   R8 CTRL-CLOSE-EVENT >IMM8 ASM-SINK ENC-CMP-RI8  C-B last JCC,
   \ Windows ends the process once a close, logoff or shutdown handler returns.
   OS-PARK,
   pass LBL,
   -1 FLIGHT-ADD,
   deny LBL,
   RAX ZERO-REG,                    \ FALSE: Windows' default runs
   last LBL,  RET, ;

\ The vectored handler: a fault inside DATA commits its page and resumes, or dies
\ if the commit fails; any other goes to crash.f's rows with rcx unchanged.
\ Each entry below is a record of its own, the crash handler's printer and the
\ die lines too.
: FAULT-STUBS, ( label label label label -- ) {: crash:label rest:label stub:label last:label :}
   LBL LBL LBL {: failed:label dump:label end:label :}
   LBL {: stop:label :}
   DATA-FAULT @ >LABEL LBL,
   RAX RCX MEM-AT ASM-SINK ENC-MOV-RM                  \ the EXCEPTION_RECORD
   8 >R32 RAX MEM-AT ASM-SINK ENC-MOV32-RM             \ its code
   RDX ACCESS-VIOLATION IMM64,
   R8 RDX ASM-SINK ENC-CMP-RR  C-NE crash JCC,
   RDX RAX FAULT-KIND-AT MEM-OFF ASM-SINK ENC-MOV-RM
   RDX 1 >IMM8 ASM-SINK ENC-CMP-RI8  C-A crash JCC,
   RDX RAX FAULT-ADDRESS-AT MEM-OFF ASM-SINK ENC-MOV-RM
   RAX RDX ASM-SINK ENC-MOV-RR
   R8 FIXED-LAYOUT:DATA-VA IMM64,
   RAX R8 ASM-SINK ENC-SUB-RR
   R8 FIXED-LAYOUT:DATA-SIZE IMM64,
   RAX R8 ASM-SINK ENC-CMP-RR  C-AE crash JCC,
   PAGE-READWRITE PUSH-IMM,  MEM-COMMIT PUSH-IMM,  COMMIT-BYTES PUSH-IMM,
   RCX RDX ASM-SINK ENC-MOV-RR
   RCX COMMIT-BYTES negate >IMM32 ASM-SINK ENC-AND-RI32
   RCX ASM-SINK ENC-PUSH
   s" VirtualAlloc" 4 WIN-CALL,
   RAX RAX ASM-SINK ENC-TEST-RR  C-E failed JCC,
   RAX -1 IMM64,  RET,
   crash rest last CRASH-HANDLER,
   \ The unhandled-exception filter: rcx = the EXCEPTION_POINTERS of an
   \ exception no handler took.
   CRASH-FILTER @ >LABEL LBL,
   CRASH-ENTRY,
   DUMP-AT @ >LABEL JMP,
   \ The frame handler: rcx = the EXCEPTION_RECORD and r8 = the CONTEXT of an
   \ exception no frame below the image's text took. It never returns.
   LBL FRAME-HANDLER !
   FRAME-HANDLER @ >LABEL LBL,
   RAX R8 UC-RIP MEM-OFF ASM-SINK ENC-MOV-RM
   RDX crash MOVABS,  RAX RDX ASM-SINK ENC-CMP-RR  C-B dump JCC,
   RDX rest MOVABS,  RAX RDX ASM-SINK ENC-CMP-RR  C-B end JCC,
   dump LBL,
   R8 ASM-SINK ENC-PUSH  RCX ASM-SINK ENC-PUSH       \ the EXCEPTION_POINTERS
   RCX RSP ASM-SINK ENC-MOV-RR
   CRASH-FILTER @ >LABEL CALL,
   RCX RSP MEM-AT ASM-SINK ENC-MOV-RM
   end LBL,
   8 >R32 RCX MEM-AT ASM-SINK ENC-MOV32-RM             \ the code
   R8 ASM-SINK ENC-PUSH  -1 PUSH-IMM,                  \ the current process
   s" TerminateProcess" 2 WIN-CALL,  UD2,
   rest LBL,
   failed LBL,
   s" hb: committing data memory failed; the faulting address:"
   EXIT-STATUS:SYSTEM RDX X64CRASH:DIE-LINE-VALUE,
   COMMIT-BAD @ >LABEL LBL,
   s" hb: committing the static data failed: Windows' commit limit is below its size in bytes:"
   EXIT-STATUS:SYSTEM RSI X64CRASH:DIE-LINE-VALUE,
   AREA-BAD @ >LABEL LBL,
   s" hb: committing the task variables failed: Windows' commit limit is below their size in bytes:"
   EXIT-STATUS:SYSTEM RSI X64CRASH:DIE-LINE-VALUE,
   ARGS-BAD @ >LABEL LBL,
   ARGS-BAD$ EXIT-STATUS:SYSTEM X64CRASH:DIE-LINE,
   IMAGE-BAD @ >LABEL LBL,
   IMAGE-BAD$ EXIT-STATUS:SYSTEM X64CRASH:DIE-LINE,
   stub last SIGNAL-STUB,
   stop LBL,
   s" (DATA-FAULT)" DATA-FAULT @ crash LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   s" (CRASH-HANDLER)" crash LABEL>N HEX-AT @ ENGINE-PRIMS:HELPER-REGISTER
   s" (CRASH-HEX)" HEX-AT @ CRASH-FILTER @ ENGINE-PRIMS:HELPER-REGISTER
   s" (CRASH-FILTER)" CRASH-FILTER @ FRAME-HANDLER @ ENGINE-PRIMS:HELPER-REGISTER
   s" (FRAME-HANDLER)" FRAME-HANDLER @ rest LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   s" (DATA-FAULT-FAILED)" failed LABEL>N COMMIT-BAD @ ENGINE-PRIMS:HELPER-REGISTER
   s" (COMMIT-BAD)" COMMIT-BAD @ AREA-BAD @ ENGINE-PRIMS:HELPER-REGISTER
   s" (AREA-BAD)" AREA-BAD @ ARGS-BAD @ ENGINE-PRIMS:HELPER-REGISTER
   s" (ARGS-BAD)" ARGS-BAD @ IMAGE-BAD @ ENGINE-PRIMS:HELPER-REGISTER
   s" (IMAGE-BAD)" IMAGE-BAD @ stub LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   s" (SIGNAL-STUB)" stub LABEL>N stop LABEL>N ENGINE-PRIMS:HELPER-REGISTER ;

\ TEXT-SIZE-CELL = .text's VirtualSize at the fixed image base. Clobbers rax.
: TEXT-SIZE, ( -- )
   0 >R32 FIXED-LAYOUT:IMAGE-VA >IMM32 ASM-SINK ENC-MOV32-RI32
   0 >R32 RAX PE:TEXT-SIZE-OFF MEM-OFF ASM-SINK ENC-MOV32-RM
   RAX TEXT-SIZE-CELL CELL! ;

$22 constant QUOTE-BYTE
$5C constant BACKSLASH-BYTE

\ The registers ARGS, uses besides rax, rcx and r11.
: ARGS-SAVE, ( -- )
   RBX ASM-SINK ENC-PUSH  RDX ASM-SINK ENC-PUSH
   RSI ASM-SINK ENC-PUSH  RDI ASM-SINK ENC-PUSH
   R8 ASM-SINK ENC-PUSH  R9 ASM-SINK ENC-PUSH  R10 ASM-SINK ENC-PUSH ;

: ARGS-RESTORE, ( -- )
   R10 ASM-SINK ENC-POP  R9 ASM-SINK ENC-POP  R8 ASM-SINK ENC-POP
   RDI ASM-SINK ENC-POP  RSI ASM-SINK ENC-POP
   RDX ASM-SINK ENC-POP  RBX ASM-SINK ENC-POP ;

\ Writes the byte register's value at rdi, which it passes.
: OUT-BYTE, ( r8 -- ) {: r:r8 :}
   r RDI MEM-AT ASM-SINK ENC-MOV8-MR  RDI ASM-SINK ENC-INC ;

\ Writes the byte in cl at rdi when write is true; rdi passes it either way.
: OUT, ( bool -- ) {: write:bool :}
   write if 1 >R8 OUT-BYTE, else RDI ASM-SINK ENC-INC then ;

\ The lead byte (rax >> shift) | mark, out.
: LEAD, ( n n bool -- ) {: shift:n mark:n write:bool :}
   write if
      RCX RAX ASM-SINK ENC-MOV-RR
      RCX shift >IMM8 ASM-SINK ENC-SHR-RI8
      RCX mark >IMM32 ASM-SINK ENC-OR-RI32
   then
   write OUT, ;

\ The continuation byte of rax's six bits from bit shift up, out.
: CONT, ( n bool -- ) {: shift:n write:bool :}
   write if
      RCX RAX ASM-SINK ENC-MOV-RR
      shift 0 > if RCX shift >IMM8 ASM-SINK ENC-SHR-RI8 then
      RCX $3F >IMM8 ASM-SINK ENC-AND-RI8
      RCX $80 >IMM32 ASM-SINK ENC-OR-RI32
   then
   write OUT, ;

public
\ rdi passes the WTF-8 bytes of the UTF-16 string at rsi through its NUL, and
\ writes them when write is true; rsi passes the string. WTF-8, not UTF-8: a
\ lone surrogate keeps its own three bytes rather than U+FFFD, since a program
\ must name what it was given. Clobbers rax, rcx and r11.
: TO-WTF8, ( bool -- ) {: write:bool :}
   LBL LBL LBL LBL {: next:label bmp:label two:label one:label :}
   LBL LBL LBL {: c12:label c6:label c0:label :}
   next LBL,
   RAX RSI MEM-AT ASM-SINK ENC-MOVZX-16-RM
   RSI 2 >IMM8 ASM-SINK ENC-ADD-RI8
   RCX RAX ASM-SINK ENC-MOV-RR
   RCX $FC00 >IMM32 ASM-SINK ENC-AND-RI32
   RCX $D800 >IMM32 ASM-SINK ENC-CMP-RI32  C-NE bmp JCC,
   RCX RSI MEM-AT ASM-SINK ENC-MOVZX-16-RM
   R11 RCX ASM-SINK ENC-MOV-RR
   R11 $FC00 >IMM32 ASM-SINK ENC-AND-RI32
   R11 $DC00 >IMM32 ASM-SINK ENC-CMP-RI32  C-NE bmp JCC,
   RSI 2 >IMM8 ASM-SINK ENC-ADD-RI8
   RAX 10 >IMM8 ASM-SINK ENC-SHL-RI8
   RAX RCX ASM-SINK ENC-ADD-RR
   RAX $10000 $D800 10 lshift - $DC00 - >IMM32 ASM-SINK ENC-ADD-RI32
   18 $F0 write LEAD,  c12 JMP,
   bmp LBL,
   RAX $80 >IMM32 ASM-SINK ENC-CMP-RI32  C-B one JCC,
   RAX $800 >IMM32 ASM-SINK ENC-CMP-RI32  C-B two JCC,
   12 $E0 write LEAD,  c6 JMP,
   two LBL,  6 $C0 write LEAD,  c0 JMP,
   c12 LBL,  12 write CONT,
   c6 LBL,  6 write CONT,
   c0 LBL,  0 write CONT,  next JMP,
   one LBL,  write if RCX RAX ASM-SINK ENC-MOV-RR then  write OUT,
   RAX RAX ASM-SINK ENC-TEST-RR  C-NE next JCC, ;
private

\ TO-WTF8, of each string of the block at rsi up to its empty one, then a NUL.
: BLOCK-TO-WTF8, ( bool -- ) {: write:bool :}
   LBL LBL {: next:label last:label :}
   next LBL,
   RAX RSI MEM-AT ASM-SINK ENC-MOVZX-16-RM
   RAX RAX ASM-SINK ENC-TEST-RR  C-E last JCC,
   write TO-WTF8,  next JMP,
   last LBL,  write if RCX ZERO-REG, then  write OUT, ;

\ rbx = the command line, rdx = the environment block. A NULL block jumps to
\ ARGS-BAD.
: ARGS-READ, ( -- )
   s" GetCommandLineW" 0 WIN-CALL,
   RBX RAX ASM-SINK ENC-MOV-RR
   s" GetEnvironmentStringsW" 0 WIN-CALL,
   RAX RAX ASM-SINK ENC-TEST-RR  C-E ARGS-BAD @ >LABEL JCC,
   RDX RAX ASM-SINK ENC-MOV-RR ;

\ r8 = na, the line's WTF-8 bytes with its NUL; r9 = ne, the block's.
: ARGS-SIZES, ( -- )
   RSI RBX ASM-SINK ENC-MOV-RR  RDI ZERO-REG,  false TO-WTF8,
   R8 RDI ASM-SINK ENC-MOV-RR
   RSI RDX ASM-SINK ENC-MOV-RR  RDI ZERO-REG,  false BLOCK-TO-WTF8,
   R9 RDI ASM-SINK ENC-MOV-RR ;

\ The UTF-16 units of the image path's buffer, the most a Windows path takes.
32768 constant IMAGE-UNITS
IMAGE-UNITS 2 * constant IMAGE-SIZE-AT     \ the u32 size argument, past the units

\ The running image's path from QueryFullProcessImageNameW, which follows a
\ rename, into a MAP-ANON, buffer pushed on the machine stack; rdi = np, its
\ WTF-8 bytes with the NUL. A failed mapping jumps to ARGS-BAD, a failed call to
\ IMAGE-BAD.
: IMAGE-READ, ( -- )
   RSI IMAGE-SIZE-AT CELL + IMM32,
   MAP-ANON,  C-B ARGS-BAD @ >LABEL JCC,
   RAX ASM-SINK ENC-PUSH
   IMAGE-UNITS >IMM32 RAX IMAGE-SIZE-AT MEM-OFF ASM-SINK ENC-MOV-MI32
   RCX RAX IMAGE-SIZE-AT MEM-OFF ASM-SINK ENC-LEA  RCX ASM-SINK ENC-PUSH
   RAX ASM-SINK ENC-PUSH  0 PUSH-IMM,  -1 PUSH-IMM,   \ the current process
   s" QueryFullProcessImageNameW" 4 WIN-CALL,
   0 >R32 0 >R32 ASM-SINK ENC-MOV32-RR
   RAX RAX ASM-SINK ENC-TEST-RR  C-E IMAGE-BAD @ >LABEL JCC,
   RSI RSP MEM-AT ASM-SINK ENC-MOV-RM  RDI ZERO-REG,  false TO-WTF8, ;

\ r10 = argv, the start of a block of 9 * (na + ne) + np + 48 bytes, stored in
\ ARGV-CELL. A failed mapping jumps to ARGS-BAD.
: ARGS-MAP, ( -- )
   RSI R8 R9 1 0 MEM-IDX ASM-SINK ENC-LEA
   RSI RSI RSI 8 16 MEM-IDX ASM-SINK ENC-LEA
   RSI RSI RDI 1 32 MEM-IDX ASM-SINK ENC-LEA
   MAP-ANON,  C-B ARGS-BAD @ >LABEL JCC,
   R10 RAX ASM-SINK ENC-MOV-RR
   R10 ARGV-CELL CELL! ;

\ Writes s at rdi, which passes it.
: OUT-STRING, ( str -- ) {: s:str :}
   s STR:LEN 0 ?do
      RCX s STR:DATA i + c@ IMM32,  1 >R8 OUT-BYTE,
   loop ;

\ rbx = the line in WTF-8, past argv's na + 1 cells; envp = rbx + na,
\ stored in ENVP-CELL; rsi = the block in WTF-8, past envp's ne + 3 cells,
\ and the image path's string after it. Pops and frees the path's buffer.
: ARGS-CONVERT, ( -- )
   RDI R10 R8 8 8 MEM-IDX ASM-SINK ENC-LEA
   RSI RBX ASM-SINK ENC-MOV-RR  RBX RDI ASM-SINK ENC-MOV-RR  true TO-WTF8,
   RDI ENVP-CELL CELL!
   RDI RDI R9 8 24 MEM-IDX ASM-SINK ENC-LEA
   RSI RDX ASM-SINK ENC-MOV-RR  RDX RDI ASM-SINK ENC-MOV-RR  true BLOCK-TO-WTF8,
   s" executable_path=" OUT-STRING,
   RSI RSP MEM-AT ASM-SINK ENC-MOV-RM  true TO-WTF8,
   RSI RDX ASM-SINK ENC-MOV-RR
   RDI ASM-SINK ENC-POP  UNMAP, ;

\ eax = the byte at rsi, which it passes.
: NEXT-BYTE, ( -- )
   RAX RSI MEM-AT ASM-SINK ENC-MOVZX-8-RM  RSI ASM-SINK ENC-INC ;

: END-STRING, ( -- )  RCX ZERO-REG,  1 >R8 OUT-BYTE, ;

\ Jumps to `yes` when eax is a space or a tab.
: IF-BLANK, ( label -- ) {: yes:label :}
   RAX $20 >IMM8 ASM-SINK ENC-CMP-RI8  C-E yes JCC,
   RAX 9 >IMM8 ASM-SINK ENC-CMP-RI8  C-E yes JCC, ;

\ An argument starts at rdi: its address goes to [r8], and r9 counts it.
: OPEN-ARG, ( -- )
   RDI R8 MEM-AT ASM-SINK ENC-MOV-MR
   R8 CELL >IMM8 ASM-SINK ENC-ADD-RI8  R9 ASM-SINK ENC-INC ;

\ Writes rcx backslashes; rcx ends 0.
: BACKSLASHES, ( -- )
   LBL LBL {: more:label done:label :}
   R11 BACKSLASH-BYTE IMM32,
   more LBL,
   RCX RCX ASM-SINK ENC-TEST-RR  C-E done JCC,
   11 >R8 OUT-BYTE,  RCX ASM-SINK ENC-DEC  more JMP,
   done LBL, ;

\ PROGRAM: argument 0, opened before its first byte; leaves to gap or end.
: PROGRAM-ARG, ( label label -- ) {: gap:label end:label :}
   LBL LBL LBL LBL {: next:label flip:label blank:label write:label :}
   OPEN-ARG,
   next LBL,  NEXT-BYTE,
   RAX QUOTE-BYTE >IMM8 ASM-SINK ENC-CMP-RI8  C-E flip JCC,
   RAX RAX ASM-SINK ENC-TEST-RR  C-E end JCC,
   blank IF-BLANK,
   write LBL,  0 >R8 OUT-BYTE,  next JMP,
   blank LBL,  R10 R10 ASM-SINK ENC-TEST-RR  C-NE write JCC,
   END-STRING,  gap JMP,
   flip LBL,  R10 1 >IMM8 ASM-SINK ENC-XOR-RI8  next JMP, ;

\ GAP, entered at gap; falls into ARGUMENT, which reads the opening byte again.
: GAP, ( label label -- ) {: gap:label done:label :}
   LBL {: skip:label :}
   skip LBL,  RSI ASM-SINK ENC-INC
   gap LBL,
   RAX RSI MEM-AT ASM-SINK ENC-MOVZX-8-RM
   RAX RAX ASM-SINK ENC-TEST-RR  C-E done JCC,
   skip IF-BLANK,
   OPEN-ARG,  R10 ZERO-REG,  RDX ZERO-REG, ;

\ ARGUMENT's quote after rdx backslashes; then to next.
: QUOTE-ARG, ( label -- ) {: next:label :}
   LBL LBL {: lit:label flip:label :}
   RCX RDX ASM-SINK ENC-MOV-RR  RCX 1 >IMM8 ASM-SINK ENC-SHR-RI8
   BACKSLASHES,
   RDX 1 >IMM32 ASM-SINK ENC-TEST-RI32  C-NE lit JCC,
   R10 R10 ASM-SINK ENC-TEST-RR  C-E flip JCC,
   RCX RSI MEM-AT ASM-SINK ENC-MOVZX-8-RM
   RCX QUOTE-BYTE >IMM8 ASM-SINK ENC-CMP-RI8  C-NE flip JCC,
   RSI ASM-SINK ENC-INC
   lit LBL,  RDX ZERO-REG,  0 >R8 OUT-BYTE,  next JMP,
   flip LBL,  RDX ZERO-REG,  R10 1 >IMM8 ASM-SINK ENC-XOR-RI8  next JMP, ;

\ ARGUMENT: rdx counts backslashes; leaves to gap or end.
: ARGUMENT, ( label label -- ) {: gap:label end:label :}
   LBL LBL LBL LBL {: next:label quote:label other:label blank:label :}
   LBL {: write:label :}
   next LBL,  NEXT-BYTE,
   RAX BACKSLASH-BYTE >IMM8 ASM-SINK ENC-CMP-RI8  C-NE quote JCC,
   RDX ASM-SINK ENC-INC  next JMP,
   quote LBL,
   RAX QUOTE-BYTE >IMM8 ASM-SINK ENC-CMP-RI8  C-NE other JCC,
   next QUOTE-ARG,
   other LBL,
   RCX RDX ASM-SINK ENC-MOV-RR  BACKSLASHES,  RDX ZERO-REG,
   RAX RAX ASM-SINK ENC-TEST-RR  C-E end JCC,
   blank IF-BLANK,
   write LBL,  0 >R8 OUT-BYTE,  next JMP,
   blank LBL,  R10 R10 ASM-SINK ENC-TEST-RR  C-NE write JCC,
   END-STRING,  gap JMP, ;

\ Splits the line at rbx, reading rsi and writing rdi, its addresses from r8 =
\ argv; ARGC-CELL = r9, r10 the quoted flag. Leaves rbx the environment.
: SPLIT-LINE, ( -- )
   LBL LBL LBL {: gap:label end:label done:label :}
   RDI RBX ASM-SINK ENC-MOV-RR  RSI RBX ASM-SINK ENC-XCHG-RR
   R8 R10 ASM-SINK ENC-MOV-RR  R9 ZERO-REG,  R10 ZERO-REG,
   gap end PROGRAM-ARG,
   gap done GAP,
   gap end ARGUMENT,
   end LBL,  END-STRING,
   done LBL,
   0 >IMM32 R8 MEM-AT ASM-SINK ENC-MOV-MI32
   R9 ARGC-CELL CELL! ;

\ envp from ENVP-CELL on: the address of each NUL-terminated string from
\ rbx up to the empty one, a null, the address of the string after the empty
\ one, then a null.
: ENV-VECTOR, ( -- )
   LBL LBL LBL {: next:label skip:label done:label :}
   R8 RBASE-REG ENVP-CELL MEM-OFF ASM-SINK ENC-MOV-RM
   next LBL,
   RAX RBX MEM-AT ASM-SINK ENC-MOVZX-8-RM
   RAX RAX ASM-SINK ENC-TEST-RR  C-E done JCC,
   RBX R8 MEM-AT ASM-SINK ENC-MOV-MR
   R8 CELL >IMM8 ASM-SINK ENC-ADD-RI8
   skip LBL,
   RAX RBX MEM-AT ASM-SINK ENC-MOVZX-8-RM  RBX ASM-SINK ENC-INC
   RAX RAX ASM-SINK ENC-TEST-RR  C-NE skip JCC,
   next JMP,
   done LBL,
   0 >IMM32 R8 MEM-AT ASM-SINK ENC-MOV-MI32
   RAX RBX 1 MEM-OFF ASM-SINK ENC-LEA  RAX R8 CELL MEM-OFF ASM-SINK ENC-MOV-MR
   0 >IMM32 R8 2 CELL * MEM-OFF ASM-SINK ENC-MOV-MI32 ;

\ The heap is the core's BLOCK-HEAP, not glibc's: nothing to set.
: HEAP-TRIM, ( -- ) ;

\ Fills ARGC-CELL, ARGV-CELL and ENVP-CELL. Keeps every register but rax, rcx
\ and r11.
: ARGS, ( -- )
   X64CODE:LBL ARGS-BAD !  X64CODE:LBL IMAGE-BAD !
   ARGS-SAVE,  ARGS-READ,  ARGS-SIZES,  IMAGE-READ,  ARGS-MAP,  ARGS-CONVERT,
   SPLIT-LINE,  ENV-VECTOR,  ARGS-RESTORE, ;

$40 constant PAGE-EXECUTE-READWRITE
2 constant FILE-MAP-WRITE
4 constant FILE-MAP-READ
$20 constant FILE-MAP-EXECUTE

\ r15 = the region, a pagefile section of REGION bytes viewed read/execute at
\ image base + REGION-OFF; r12 = its read/write view, where Windows places it,
\ - r15; r14 = 0. The views
\ keep the section once its handle closes. A failure unmaps and closes what it
\ made, then jumps to REGION-BAD with rsi = the region's bytes, which every
\ call keeps. Clobbers rax, rcx, rsi, r8 and r11.
: CODE-REGION, ( -- )
   X64CODE:LBL X64CODE:LBL X64CODE:LBL {: unview:label close:label done:label :}
   ENGINE-GPR:X64-CP >R64 {: cp:r64 :}
   cp RBASE-REG REGION-OFF FIXED-LAYOUT:CODE-OFF - MEM-OFF ASM-SINK ENC-LEA
   RSI REGION IMM64,
   0 PUSH-IMM,  REGION PUSH-IMM,  0 PUSH-IMM,
   PAGE-EXECUTE-READWRITE PUSH-IMM,  0 PUSH-IMM,  -1 PUSH-IMM,   \ INVALID_HANDLE_VALUE
   s" CreateFileMappingW" 6 WIN-CALL,
   RAX RAX ASM-SINK ENC-TEST-RR  C-E REGION-BAD @ >LABEL JCC,
   R8 RAX ASM-SINK ENC-MOV-RR
   cp ASM-SINK ENC-PUSH  REGION PUSH-IMM,  0 PUSH-IMM,  0 PUSH-IMM,
   FILE-MAP-READ FILE-MAP-EXECUTE or PUSH-IMM,  R8 ASM-SINK ENC-PUSH
   s" MapViewOfFileEx" 6 WIN-CALL,
   RAX cp ASM-SINK ENC-CMP-RR  C-NE close JCC,
   0 PUSH-IMM,  REGION PUSH-IMM,  0 PUSH-IMM,  0 PUSH-IMM,
   FILE-MAP-WRITE PUSH-IMM,  R8 ASM-SINK ENC-PUSH
   s" MapViewOfFileEx" 6 WIN-CALL,
   RAX RAX ASM-SINK ENC-TEST-RR  C-E unview JCC,
   DELTA-REG RAX ASM-SINK ENC-MOV-RR
   DELTA-REG cp ASM-SINK ENC-SUB-RR
   R8 ASM-SINK ENC-PUSH  s" CloseHandle" 1 WIN-CALL,
   ENGINE-GPR:X64-NDICT >R64 ZERO-REG,
   done JMP,
   unview X64CODE:LBL,  cp ASM-SINK ENC-PUSH  s" UnmapViewOfFile" 1 WIN-CALL,
   close X64CODE:LBL,  R8 ASM-SINK ENC-PUSH  s" CloseHandle" 1 WIN-CALL,
   REGION-BAD @ >LABEL JMP,
   done X64CODE:LBL, ;

\ The code area's end, r15 its start, stored after DATA-INIT,. Clobbers rax.
: REGION-END, ( -- )
   RAX ENGINE-GPR:X64-CP >R64 REGION MEM-OFF ASM-SINK ENC-LEA
   RAX END-CELL CELL! ;

\ A Windows engine has no breakpoint trap or handler: these emit nothing.
: BP-HANDLER, ( label label -- ) 2drop ;
: TRAP, ( label label -- ) 2drop ;

public

\ rax = this thread's pointer: gs:$30 is its TEB's own address, NT_TIB.Self,
\ page-aligned and never 0 or 1.
: CB-SELF, ( -- )
   RAX $30 ASM-SINK ENC-MOV-GS ;

\ `allot`'s grow path, rdx = the old DP and rdi = the new one, at or above it:
\ commits [rdx, rdi). Keeps every register but rax, rcx and r11.
: ALLOT-COMMIT, ( -- )
   LBL {: done:label :}
   RDX RDI ASM-SINK ENC-CMP-RR  C-E done JCC,
   PAGE-READWRITE PUSH-IMM,  MEM-COMMIT PUSH-IMM,
   RCX RDI ASM-SINK ENC-MOV-RR  RCX RDX ASM-SINK ENC-SUB-RR  RCX ASM-SINK ENC-PUSH
   RDX ASM-SINK ENC-PUSH
   s" VirtualAlloc" 4 WIN-CALL,
   RAX RAX ASM-SINK ENC-TEST-RR  C-NE done JCC,
   RAX RDI ASM-SINK ENC-MOV-RR  RAX RDX ASM-SINK ENC-SUB-RR
   s" hb: committing the allotted data failed: Windows' commit limit is below its size in bytes:"
   EXIT-STATUS:SYSTEM RAX X64CRASH:DIE-LINE-VALUE,
   done LBL, ;

\ No profiler entry: neither label is bound, and nothing refers to them.
: SAMPLE-ENTRY, ( label label -- ) 2drop ;

\ Keeps STACK-ABI:SIGNAL-BYTES of this thread's stack for the vectored handler
\ after a machine-stack overflow. Keeps every register but rax, rcx and r11.
: SIGNAL-STACK, ( -- )
   X64CODE:LBL {: ok:label :}
   STACK-ABI:SIGNAL-BYTES PUSH-IMM,                 \ the ULONG it reads and writes
   RAX RSP ASM-SINK ENC-MOV-RR  RAX ASM-SINK ENC-PUSH
   s" SetThreadStackGuarantee" 1 WIN-CALL,
   RSP RSP 8 MEM-OFF ASM-SINK ENC-LEA
   0 >R32 0 >R32 ASM-SINK ENC-MOV32-RR             \ the BOOL, zero-extended
   RAX RAX ASM-SINK ENC-TEST-RR  C-NE ok JCC,
   s" hb: reserving the fault handler's stack failed (SetThreadStackGuarantee)"
   EXIT-STATUS:SYSTEM X64CRASH:DIE-LINE,
   ok X64CODE:LBL, ;

;using
;using
;package
