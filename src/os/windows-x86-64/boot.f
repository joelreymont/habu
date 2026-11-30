\ boot.f - the windows-x86-64 seam's boot words, package X64BOOT: the VM
\ stacks, the DATA window and its fill from the PE carrier, and the vectored
\ exception handler that commits DATA's pages on first touch.
\
\ Windows never overcommits, so DATA is reserved whole at DATA-VA and each page
\ is committed by the handler when code first touches it. A kernel32 call
\ handed an uncommitted page fails instead of faulting: the seam's calls that
\ pass a buffer probe it first (sys.f PROBE,).
require src/core/exit-status.f
require src/habu/layout.f
require src/habu/stack-abi.f
require src/habu/crash-x64.f
require src/arch/x86-64/asm.f
require src/arch/x86-64/icode.f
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

\ The label of the line an out-of-memory start dies with, which ARGS, makes
\ and FAULT-STUBS, binds.
variable ARGS-BAD

\ Push n as the next WIN-CALL, argument, through rax.
: ARG, ( n -- ) {: v:n :}
   RAX v IMM64,  RAX ASM-SINK ENC-PUSH ;

: STACK-BAD$ ( -- str )
   s" hb: reserving and committing a guarded VM stack failed; its size in bytes:" ;
: DATA-BAD$ ( -- str )
   s" hb: reserving the fixed data region at its address failed; its size in bytes:" ;
: ARGS-BAD$ ( -- str )
   s" hb: reading the arguments and environment failed: Windows is out of memory" ;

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
\ the convention lets it clobber, so it keeps every VM register. The line
\ ARGS, dies with follows it.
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
   ARGS-BAD @ >LABEL LBL,
   ARGS-BAD$ EXIT-STATUS:SYSTEM X64CRASH:DIE-LINE,
   last LBL, ;

\ TEXT-SIZE-CELL = .text's VirtualSize at the fixed image base. Clobbers rax.
: TEXT-SIZE, ( -- )
   0 >R32 LINUX-LAYOUT:IMAGE-VA >IMM32 ASM-SINK ENC-MOV32-RI32
   0 >R32 RAX PE:TEXT-SIZE-OFF MEM-OFF ASM-SINK ENC-MOV32-RM
   RAX TEXT-SIZE-CELL CELL! ;

65001 constant CP-UTF8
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

\ rax = WideCharToMultiByte(CP-UTF8, 0, text, ...), its int zero-extended;
\ the caller pushed arguments 8 down to 4 first.
: TO-UTF8, ( r64 -- ) {: text:r64 :}
   text ASM-SINK ENC-PUSH  0 ARG,  CP-UTF8 ARG,
   s" WideCharToMultiByte" 8 WIN-CALL,
   0 >R32 0 >R32 ASM-SINK ENC-MOV32-RR ;

\ rdi = the UTF-16 units of the block at rdx through its closing NUL: each
\ string is passed through its NUL until an empty one.
: ENV-UNITS, ( -- )
   LBL LBL LBL {: next:label skip:label done:label :}
   RCX RDX ASM-SINK ENC-MOV-RR
   next LBL,
   RAX RCX MEM-AT ASM-SINK ENC-MOVZX-16-RM
   RAX RAX ASM-SINK ENC-TEST-RR  C-E done JCC,
   skip LBL,
   RAX RCX MEM-AT ASM-SINK ENC-MOVZX-16-RM
   RCX 2 >IMM8 ASM-SINK ENC-ADD-RI8
   RAX RAX ASM-SINK ENC-TEST-RR  C-NE skip JCC,
   next JMP,
   done LBL,
   RCX RDX ASM-SINK ENC-SUB-RR
   RCX 1 >IMM8 ASM-SINK ENC-SHR-RI8
   RDI RCX 1 MEM-OFF ASM-SINK ENC-LEA ;

\ rbx = the command line, rdx = the environment block, rdi its units. A
\ NULL block jumps to ARGS-BAD.
: ARGS-READ, ( -- )
   s" GetCommandLineW" 0 WIN-CALL,
   RBX RAX ASM-SINK ENC-MOV-RR
   s" GetEnvironmentStringsW" 0 WIN-CALL,
   RAX RAX ASM-SINK ENC-TEST-RR  C-E ARGS-BAD @ >LABEL JCC,
   RDX RAX ASM-SINK ENC-MOV-RR
   ENV-UNITS, ;

\ r8 = na, the line's UTF-8 bytes with its NUL; r9 = ne, the block's.
: ARGS-SIZES, ( -- )
   0 ARG,  0 ARG,  0 ARG,  0 ARG,  -1 ARG,  RBX TO-UTF8,
   R8 RAX ASM-SINK ENC-MOV-RR
   0 ARG,  0 ARG,  0 ARG,  0 ARG,  RDI ASM-SINK ENC-PUSH  RDX TO-UTF8,
   R9 RAX ASM-SINK ENC-MOV-RR ;

\ r10 = argv, the start of a block of 9 * (na + ne) + 16 bytes, stored in
\ ARGV-CELL. A failed mapping jumps to ARGS-BAD.
: ARGS-MAP, ( -- )
   RSI R8 R9 1 0 MEM-IDX ASM-SINK ENC-LEA
   RSI RSI RSI 8 16 MEM-IDX ASM-SINK ENC-LEA
   MAP-ANON,  C-B ARGS-BAD @ >LABEL JCC,
   R10 RAX ASM-SINK ENC-MOV-RR
   R10 ARGV-CELL CELL! ;

\ rbx = the line in UTF-8, past argv's na + 1 cells; envp = rbx + na,
\ stored in ENVP-CELL; rsi = the block in UTF-8, past envp's ne + 1 cells.
: ARGS-CONVERT, ( -- )
   RCX RBX ASM-SINK ENC-MOV-RR
   RBX R10 R8 8 8 MEM-IDX ASM-SINK ENC-LEA
   0 ARG,  0 ARG,  R8 ASM-SINK ENC-PUSH  RBX ASM-SINK ENC-PUSH
   -1 ARG,  RCX TO-UTF8,
   RSI RBX R8 1 0 MEM-IDX ASM-SINK ENC-LEA
   RSI ENVP-CELL CELL!
   RSI RSI R9 8 8 MEM-IDX ASM-SINK ENC-LEA
   0 ARG,  0 ARG,  R9 ASM-SINK ENC-PUSH  RSI ASM-SINK ENC-PUSH
   RDI ASM-SINK ENC-PUSH  RDX TO-UTF8, ;

\ eax = the byte at rsi, which it passes.
: NEXT-BYTE, ( -- )
   RAX RSI MEM-AT ASM-SINK ENC-MOVZX-8-RM  RSI ASM-SINK ENC-INC ;

\ Writes the byte register's value at rdi, which it passes.
: OUT-BYTE, ( r8 -- ) {: r:r8 :}
   r RDI MEM-AT ASM-SINK ENC-MOV8-MR  RDI ASM-SINK ENC-INC ;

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

\ PROGRAM, argument 0, opened before its first byte: a quote flips quoted,
\ a blank outside quotes ends it and goes to `gap`, a NUL goes to `end`;
\ any other byte, a backslash too, is written.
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

\ GAP, entered at `gap`: blanks are passed, a NUL goes to `done`, and any
\ other byte opens an argument, quoted off and no backslashes counted, and
\ is read again by ARGUMENT, which follows.
: GAP, ( label label -- ) {: gap:label done:label :}
   LBL {: skip:label :}
   skip LBL,  RSI ASM-SINK ENC-INC
   gap LBL,
   RAX RSI MEM-AT ASM-SINK ENC-MOVZX-8-RM
   RAX RAX ASM-SINK ENC-TEST-RR  C-E done JCC,
   skip IF-BLANK,
   OPEN-ARG,  R10 ZERO-REG,  RDX ZERO-REG, ;

\ ARGUMENT's quote after rdx backslashes: half of them are written. After an
\ even count, a quote follows a quoted quote, which is passed, else quoted
\ flips; after an odd count a quote is written. Then to `next`.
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

\ ARGUMENT: a backslash is counted in rdx, a quote is QUOTE-ARG,'s. Any
\ other byte writes the counted backslashes first: then a blank outside
\ quotes ends the argument and goes to `gap`, a NUL goes to `end`, and any
\ other byte is written.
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

\ Splits the line at rbx in place, from rsi to rdi, its addresses from r8 =
\ argv on, then a null; ARGC-CELL = r9, the count. r10 is the quoted flag.
\ rbx = the block. The output never outruns the input it has read.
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
\ rbx up to the empty one, then a null.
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
   0 >IMM32 R8 MEM-AT ASM-SINK ENC-MOV-MI32 ;

\ Builds what the Linux kernel hands a process (env-base.f): Windows gives
\ one UTF-16 command line and one block of NAME=value strings. Both become
\ UTF-8 through WideCharToMultiByte in one MAP-ANON, block: argv's na + 1
\ cells, the line's na bytes, envp's ne + 1 cells, the environment's ne
\ bytes. Every argument and variable takes a byte, so the cell counts bound
\ them and the line is split in one pass, in place, by the C runtime's
\ rules: PROGRAM-ARG,, GAP, and ARGUMENT, are the machine's three phases.
\ Keeps every register but rax, rcx and r11.
: ARGS, ( -- )
   X64CODE:LBL ARGS-BAD !
   ARGS-SAVE,  ARGS-READ,  ARGS-SIZES,  ARGS-MAP,  ARGS-CONVERT,
   SPLIT-LINE,  ENV-VECTOR,  ARGS-RESTORE, ;

\ No signal stub: the label is dropped.
: PUBLISH-STUB, ( label -- ) drop ;

\ An engine build alone runs these, and the builder rejects one for this
\ target: they emit nothing.
: CODE-REGION, ( -- ) ;
: OCC-INIT, ( -- ) ;
: BP-HANDLER, ( label label -- ) 2drop ;
: TRAP, ( label label -- ) 2drop ;

public

: CB-SELF, ( -- ) ;

\ No profiler entry: neither label is bound, and nothing refers to them.
: SAMPLE-ENTRY, ( label label -- ) 2drop ;

\ No signals, so no signal stack.
: SIGNAL-STACK, ( -- ) ;

;using
;using
;package
