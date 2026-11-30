\ boot.f - the windows-x86-64 seam's boot words, package X64BOOT: the VM
\ stacks, the DATA window and its fill from the PE carrier, and the vectored
\ exception handler that commits DATA's pages on first touch.
\
\ Windows never overcommits, so DATA is reserved whole at DATA-VA and each page
\ is committed by the handler when code first touches it. A kernel32 call
\ handed an uncommitted page fails instead of faulting: the seam's calls that
\ pass a buffer probe it first (sys.f PROBE,).
require src/core/exit-status.f
require src/lib/string.f
require src/core/cell.f
require src/habu/layout.f
require src/habu/stack-abi.f
require src/habu/fault-record.f
require src/habu/crash-x64.f
require src/arch/x86-64/asm.f
require src/arch/x86-64/icode.f
require src/compiler/target/model.f
require src/compiler/target/native-binding.f
require src/os/windows-x86-64/sys.f
require src/os/windows-x86-64/pe.f
require src/os/linux/layout.f
require src/habu/boot-x64.f

package X64BOOT
using X64ASM
using X64CODE

\ The handler's facts: the access violation's code, where EXCEPTION_RECORD
\ holds ExceptionInformation[1], the faulting address, and the page it commits.
$C0000005 constant ACCESS-VIOLATION
40 constant FAULT-ADDRESS-AT
$1000 constant COMMIT-BYTES

\ The commit-on-touch handler's label, which DATA-REGION, makes and registers
\ and FAULT-STUBS, binds.
variable DATA-FAULT

\ Push n as the next WIN-CALL, argument, through rax.
: ARG, ( n -- ) {: v:n :}
   RAX v IMM64,  RAX ASM-SINK ENC-PUSH ;

: STACK-BAD$ ( -- str )
   s" hb: reserving and committing a guarded VM stack failed; its size in bytes:" ;
: DATA-BAD$ ( -- str )
   s" hb: reserving the fixed data region at its address failed; its size in bytes:" ;

\ One guarded VM stack of `cap` bytes, its base in `dst`: a reservation of cap
\ plus three guard pages with no access, then cap bytes committed read/write
\ at the first PAGE-BYTES boundary at least one page in, so at least one
\ inaccessible page lies below the base and one above base + cap. Either
\ failure reaches `bad` with rsi = cap plus the three pages, the size its line
\ prints. Clobbers rax, rcx, rsi, rdi and r11.
: MAP-STACK, ( n r64 label -- ) {: cap:n dst:r64 bad:label :}
   cap STACK-ABI:PAGE-BYTES 3 * + {: span:n :}
   PAGE-NOACCESS ARG,  MEM-RESERVE ARG,  span ARG,  0 ARG,
   s" VirtualAlloc" 4 WIN-CALL,
   RSI span IMM64,
   RAX RAX ASM-SINK ENC-TEST-RR  C-E bad JCC,
   RDI RAX STACK-ABI:PAGE-BYTES 2 * 1- MEM-OFF ASM-SINK ENC-LEA
   RDI STACK-ABI:PAGE-BYTES negate >IMM32 ASM-SINK ENC-AND-RI32
   PAGE-READWRITE ARG,  MEM-COMMIT ARG,  cap ARG,  RDI ASM-SINK ENC-PUSH
   s" VirtualAlloc" 4 WIN-CALL,
   RAX RDI ASM-SINK ENC-CMP-RR  C-NE bad JCC,
   dst RDI ASM-SINK ENC-MOV-RR ;

\ rax = rdi = DATA, the DATA-SIZE reservation at DATA-VA; then the handler
\ that commits its pages is registered first in line, before any code touches
\ DATA. Clobbers rcx and r11.
: DATA-REGION, ( -- )
   X64CODE:LBL DATA-FAULT !
   PAGE-READWRITE ARG,  MEM-RESERVE ARG,  LINUX-LAYOUT:DATA-SIZE ARG,
   LINUX-LAYOUT:DATA-VA VA>N ARG,
   s" VirtualAlloc" 4 WIN-CALL,
   RDI LINUX-LAYOUT:DATA-VA VA>N IMM64,
   RAX RDI ASM-SINK ENC-CMP-RR  C-NE DATA-BAD @ >LABEL JCC,
   RAX DATA-FAULT @ >LABEL MOVABS,  RAX ASM-SINK ENC-PUSH  1 ARG,
   s" AddVectoredExceptionHandler" 2 WIN-CALL,
   RAX RDI ASM-SINK ENC-MOV-RR ;

\ rax = the carrier's first byte: the image base plus .data's RVA, the u32 at
\ header offset PE:CARRIER-RVA-OFF.
: CARRIER-BASE, ( -- )
   0 >R32 LINUX-LAYOUT:IMAGE-VA >IMM32 ASM-SINK ENC-MOV32-RI32
   0 >R32 RAX PE:CARRIER-RVA-OFF MEM-OFF ASM-SINK ENC-MOV32-RM
   RAX LINUX-LAYOUT:IMAGE-VA >IMM32 ASM-SINK ENC-ADD-RI32 ;

\ The cell runs the table's last record [from][to] names are stored first, then
\ each page run [off][bytes] copies the carrier's next bytes, from its first
\ on, to DATA + off; the handler commits DATA's pages as they are written.
: DATA-FILL, ( label label -- )
   {: first:label last:label :}
   LBL LBL {: more:label done:label :}
   R9 last MOVABS,
   R8 R9 -16 MEM-OFF ASM-SINK ENC-MOV-RM
   RSI R9 -8 MEM-OFF ASM-SINK ENC-MOV-RM
   CARRIER-BASE,
   R8 RAX ASM-SINK ENC-ADD-RR
   RSI RAX ASM-SINK ENC-ADD-RR
   STORE-RUNS,
   CARRIER-BASE,
   RSI RAX ASM-SINK ENC-MOV-RR
   R9 first MOVABS,
   more LBL,
   RAX last MOVABS,
   RAX 16 >IMM8 ASM-SINK ENC-SUB-RI8
   R9 RAX ASM-SINK ENC-CMP-RR C-AE done JCC,
   RDI R9 MEM-AT ASM-SINK ENC-MOV-RM
   RCX R9 8 MEM-OFF ASM-SINK ENC-MOV-RM
   RAX LINUX-LAYOUT:DATA-VA VA>N IMM64,
   RDI RAX ASM-SINK ENC-ADD-RR
   ASM-SINK ENC-REP-MOVSB
   R9 16 >IMM8 ASM-SINK ENC-ADD-RI8
   more JMP,
   done LBL, ;

\ Nothing: DATA-REGION, registered the handler, which DATA's first store needs.
: INSTALL-CRASH, ( label label -- ) 2drop ;

\ Bind the commit-on-touch handler at the label DATA-REGION, made, with the
\ crash, restorer and stub labels at its entry and the last after it. It is a
\ Microsoft x64 vectored handler, rcx = EXCEPTION_POINTERS: an access violation
\ whose address less DATA-VA is below DATA-SIZE commits that page read/write
\ and answers EXCEPTION_CONTINUE_EXECUTION (-1); any other exception answers
\ EXCEPTION_CONTINUE_SEARCH (0). It uses rax, rcx, rdx and r11 alone, which
\ the convention lets it clobber, so it keeps every VM register.
: FAULT-STUBS, ( label label label label -- ) {: crash:label rest:label stub:label last:label :}
   LBL LBL {: search:label failed:label :}
   DATA-FAULT @ >LABEL LBL,  crash LBL,  rest LBL,  stub LBL,
   RAX RCX MEM-AT ASM-SINK ENC-MOV-RM                  \ the EXCEPTION_RECORD
   1 >R32 RAX MEM-AT ASM-SINK ENC-MOV32-RM             \ its code
   RDX ACCESS-VIOLATION IMM64,
   RCX RDX ASM-SINK ENC-CMP-RR  C-NE search JCC,
   RDX RAX FAULT-ADDRESS-AT MEM-OFF ASM-SINK ENC-MOV-RM
   RAX RDX ASM-SINK ENC-MOV-RR
   RCX LINUX-LAYOUT:DATA-VA VA>N IMM64,
   RAX RCX ASM-SINK ENC-SUB-RR
   RCX LINUX-LAYOUT:DATA-SIZE IMM64,
   RAX RCX ASM-SINK ENC-CMP-RR  C-AE search JCC,
   PAGE-READWRITE ARG,  MEM-COMMIT ARG,  COMMIT-BYTES ARG,
   RCX RDX ASM-SINK ENC-MOV-RR
   RCX COMMIT-BYTES negate >IMM32 ASM-SINK ENC-AND-RI32
   RCX ASM-SINK ENC-PUSH
   s" VirtualAlloc" 4 WIN-CALL,
   RAX RAX ASM-SINK ENC-TEST-RR  C-E failed JCC,
   RAX -1 IMM64,  RET,
   search LBL,
   RAX ZERO-REG,  RET,
   failed LBL,
   s" hb: committing data memory failed; the faulting address:"
   EXIT-STATUS:SYSTEM RDX X64CRASH:DIE-LINE-VALUE,
   last LBL, ;

\ Rejects the build: a windows-x86-64 target builds programs, not an engine.
: NO-ENGINE ( -- )
   s" windows-x86-64" RTARGET:RESOLVE RTARGET:UNSUPPORTED ;

: CODE-REGION, ( -- ) NO-ENGINE ;

\ TEXT-SIZE-CELL = .text's VirtualSize at the fixed image base. Clobbers rax.
: TEXT-SIZE, ( -- )
   0 >R32 LINUX-LAYOUT:IMAGE-VA >IMM32 ASM-SINK ENC-MOV32-RI32
   0 >R32 RAX PE:TEXT-SIZE-OFF MEM-OFF ASM-SINK ENC-MOV32-RM
   RAX TEXT-SIZE-CELL CELL! ;

\ The argument cells stay zero: no argument vector is read.
: ARGS, ( -- ) ;

: OCC-INIT, ( -- ) NO-ENGINE ;

\ No signal stub: the label is dropped.
: PUBLISH-STUB, ( label -- ) drop ;

: BP-HANDLER, ( label label -- ) 2drop NO-ENGINE ;

: TRAP, ( label label -- ) 2drop NO-ENGINE ;

public

\ No profiler entry: neither label is bound, and nothing refers to them.
: SAMPLE-ENTRY, ( label label -- ) 2drop ;

\ No signals, so no signal stack.
: SIGNAL-STACK, ( -- ) ;

\ rax = this thread's TEB, NT_TIB.Self at gs:[$30]: the twin of the Linux
\ seam's fs:0.
: CB-SELF, ( -- )
   RAX $30 ASM-SINK ENC-MOV-GS ;

;using
;using
;package
