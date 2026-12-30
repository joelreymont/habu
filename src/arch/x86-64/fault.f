\ fault.f - the x86-64 crash handler, package X64BOOT: its rows, the line
\ printer and the dump. What each reads of the interrupted thread, and the
\ handler's entry, resume and death, are the words its OS's fault-frame.f
\ gives.
\
\ The handler is the twin of crash.f EMIT-CRASH-HANDLER. It resumes the thread
\ only at another rip, so it owns every register: it keeps what FAULT-ENTRY,
\ takes and the text base where neither the printer nor an OS call writes.
\
\ It gives a fault the first of crash.f's rows that holds, rows 1 to 6 only to
\ a memory fault: a SIGSEGV or SIGBUS on Linux, an ACCESS_VIOLATION,
\ IN_PAGE_ERROR or STACK_OVERFLOW on Windows. Any other signal or exception
\ goes where NOT-OURS sends it.
\ 0. a saved rip in the crash handler's own code: FAULT-DIE,, no dump;
\ 1. not a fetch (rip = fault address), and the fault address within
\    STACK-ABI:MACHINE-REACH of the saved rsp, either side: the machine
\    stack's overflow. Where row 2's test finds Habu code, FAULT-MARK-CELL is
\    clear and HND-CELL holds a catch frame, the throw of
\    EXIT-STATUS:STACK-BOUNDS as row 6 delivers it, on Linux; otherwise, and
\    on Windows, whose overflow uses up the thread's guard page, crash.f's
\    machine-stack record, `in` the word at the saved rip where Habu code
\    faulted and `at` the rip where other code did, and exit
\    EXIT-STATUS:STACK-BOUNDS;
\ 2. not Habu code -- a saved r13 of 0, code interrupted on this thread's
\    Linux signal stack, or a code pc in the handlers FAULT-STUBS, lays out
\    or outside the image's text and the code region's code, or a fetch from
\    a call to foreign code, whose return point holds its FOREIGN-MARK: where
\    NOT-OURS sends it, the dump on Linux, passed on on Windows so a DLL's own
\    handler gets its own faults; when none takes it, the dump comes from
\    boot.f's frame handler when the fault's thread runs Habu code, from the
\    unhandled-exception filter when it does not. It reads no saved register
\    but [saved rsp] and the mark, which MARK, bounds. The code pc is the
\    saved rip, or for a fetch the call that jumped, at the return point less
\    1 it left at [saved rsp], read with no bound: a fetch leaves rsp where
\    the jumping code's stack was, as a call wrote [rsp] and a jmp or ret
\    left rsp in the stack, and a fault reading it is row 0's;
\ 3. FAULT-MARK-CELL set in the saved r13's DATA, a fault while one is
\    delivered: where NOT-OURS sends it, as row 2;
\ 4. the data stack's low guard page and FLOORREC-CELL set: the thread resumes
\    at FLOORREC-CELL's entry, the underdepth throw, as RESUME-AT, leaves it;
\ 5. the page below a data, return or loop stack's base or the page at its
\    capacity: with a catch frame in HND-CELL, the throw of
\    EXIT-STATUS:STACK-BOUNDS as row 6 delivers it, with that stack's record
\    and its message as the kind's text; with none, that stack's record, `in`
\    the word at the saved rip, and exit EXIT-STATUS:STACK-BOUNDS; a base that
\    is zero or not PAGE-BYTES aligned is no stack;
\ 6. anything else, a fetch included: it sets FAULT-MARK-CELL, writes the
\    E-MEMORY-FAULT record, a jump's for a fetch or for a #GP at any
\    `call rax`, as a target that is not canonical raises, with the target as
\    its address, `in` the word at the code pc, or at the caller's return point
\    less 1 when the jumping call's return point holds EXEC-MARK, a
\    primitive's call of a passed execution token (execute, catch, c2-invoke
\    ...), and resumes the thread at LFAULTREC as RESUME-AT, leaves it,
\    with rax = EXIT-STATUS:MEMORY-FAULT and every other register as it faulted, so r13 is DATA, where the
\    kernel's THROW, throws the code, whose REASON:TEXT$ at the catch answers
\    its kind, address and word.
\
\ The dump writes to fd 2, one write per line: HEAD$, then sixteen lowercase
\ hex digits per line for the signal or the exception code, the sixteen
\ registers by number and rip, then the 24 bytes from rip - 8 as three cells in
\ memory order, each 0 unless its eight bytes lie in the code region.
\ The region lies a fixed distance past the text, so its base comes
\ rip-relative, never from a saved register, and the handler reads no address it
\ cannot prove mapped. Then FAULT-DIE,, as row 0 without the dump: Linux dies
\ by the signal, Windows passes the exception on, which ends the process with
\ its code when no later handler takes it.
require src/core/exit-status.f
require src/lib/string.f
require src/core/cell.f
require src/habu/layout.f
require src/habu/stack-abi.f
require src/habu/fault-record.f
require src/habu/crash-x64.f
require src/arch/x86-64/asm.f
require src/arch/x86-64/icode.f
require src/arch/x86-64/rt.f
require src/os/fixed-layout.f
require src/habu/boot-x64.f
HB-TARGET-LINUX? [if]
   require src/os/linux-x86-64/sys.f
   require src/os/linux-x86-64/fault-frame.f
[then]
HB-TARGET-WINDOWS? [if]
   require src/os/windows-x86-64/sys.f
   require src/os/windows-x86-64/fault-frame.f
[then]

package X64BOOT
using X64ASM
using X64CODE

REGION-OFF FIXED-LAYOUT:CODE-OFF - constant REGION-FROM-TEXT

\ A line is sixteen digits and a newline, built in LINE-FRAME bytes below rsp.
\ Digit n takes the value's nibble n, counted from the least significant, to
\ place n xor the order mask: VALUE-ORDER puts the most significant nibble
\ first, MEMORY-ORDER each byte's two digits in address order.
16 constant DIGITS
DIGITS 1+ constant LINE-BYTES
3 CELL * constant LINE-FRAME
15 constant VALUE-ORDER
1 constant MEMORY-ORDER
$F constant NIBBLE

: HEX$ ( -- str ) s" 0123456789abcdef" ;
: HEAD$ ( -- str )
   S\" habu-crash regs [sig rax rcx rdx rbx rsp rbp rsi rdi r8..r15 rip] code [rip-8 rip rip+8], hex one-per-line:\n" ;

\ Bind the printer at the label: called with rax = the value and rdx = the
\ order mask, it writes one line to fd 2 in one write, its frame below the frame
\ record it opens. It clobbers rax rcx rdx rsi rdi r8 r11.
: HEX-LINE, ( label -- ) {: at:label :}
   X64CODE:LBL X64CODE:LBL {: digits:label next:label :}
   RDI R64>N >R8 {: low:r8 :}
   at X64CODE:LBL,  X64RT:RECORD-OPEN,
   RSP LINE-FRAME >IMM8 ASM-SINK ENC-SUB-RI8
   R8 digits MOVABS,
   RCX ZERO-REG,
   next X64CODE:LBL,
      RSI RCX ASM-SINK ENC-MOV-RR  RSI RDX ASM-SINK ENC-XOR-RR
      RDI RAX ASM-SINK ENC-MOV-RR  RDI NIBBLE >IMM8 ASM-SINK ENC-AND-RI8
      RDI R8 RDI 1 0 MEM-IDX ASM-SINK ENC-MOVZX-8-RM
      low RSP RSI 1 0 MEM-IDX ASM-SINK ENC-MOV8-MR
      RAX 4 >IMM8 ASM-SINK ENC-SHR-RI8
      RCX ASM-SINK ENC-INC
      RCX DIGITS >IMM8 ASM-SINK ENC-CMP-RI8  C-NE next JCC,
   RDI STR:LF IMM64,  low RSP DIGITS MEM-OFF ASM-SINK ENC-MOV8-MR
   RDI STDERR IMM64,  RSI RSP ASM-SINK ENC-MOV-RR  RDX LINE-BYTES IMM64,
   OS-WRITE,
   X64ASM:RSP LINE-FRAME X64ASM:>IMM8 X64CODE:ASM-SINK X64ASM:ENC-ADD-RI8
   X64RT:RECORD-CLOSE,  X64CODE:RET,
   digits HEX$ X64CODE:DATA-AFTER ;

: PRINT, ( label n -- ) {: hex:label order:n :}
   RDX order IMM64,  hex CALL, ;

\ One VM stack's guard case, with rdi = DATA and rsi = the fault address: rax
\ = its base from the DATA cell `base`, skipped when that is zero or not
\ PAGE-BYTES aligned; a fault in the page below the base branches to `hit`,
\ then what the quotation emits adds the capacity to rax and a fault in the
\ page there branches to `hit` too. It clobbers rax and rcx.
: GUARD-CASE, ( [ -- ] n label -- ) {: base:n hit:label :}
   X64CODE:LBL {: next:label :}
   RAX RDI base MEM-OFF ASM-SINK ENC-MOV-RM
   RAX RAX ASM-SINK ENC-TEST-RR  C-E next JCC,
   RAX STACK-ABI:PAGE-BYTES 1- >IMM32 ASM-SINK ENC-TEST-RI32  C-NE next JCC,
   RCX RSI ASM-SINK ENC-MOV-RR  RCX RAX ASM-SINK ENC-SUB-RR
   RCX STACK-ABI:PAGE-BYTES >IMM32 ASM-SINK ENC-ADD-RI32
   RCX STACK-ABI:PAGE-BYTES >IMM32 ASM-SINK ENC-CMP-RI32  C-B hit JCC,
   execute
   RCX RSI ASM-SINK ENC-MOV-RR  RCX RAX ASM-SINK ENC-SUB-RR
   RCX STACK-ABI:PAGE-BYTES >IMM32 ASM-SINK ENC-CMP-RI32  C-B hit JCC,
   next X64CODE:LBL, ;

\ Resumes at r8's entry as if the faulting rip called it, rip + 1 below rsp;
\ a fetch gets none, no room none and r8 + ENTRY-OPEN-BYTES. Clobbers rax rcx r8, NO-ROOM,'s.
\ The no-room path is NO-ROOM,'s own: on an OS that always has room it would be
\ code no branch reaches, which a program's link cuts and an engine keeps.
: RESUME-AT, ( -- )
   X64CODE:LBL {: at:label :}
   at NO-ROOM,
   RAX UC-REG UC-RIP MEM-OFF ASM-SINK ENC-MOV-RM
   RAX INFO-REG SI-ADDR MEM-OFF ASM-SINK ENC-CMP-RM  C-E at JCC,
   RAX ASM-SINK ENC-INC
   RCX UC-REG RSP UC-GREG MEM-OFF ASM-SINK ENC-MOV-RM
   RCX CELL >IMM8 ASM-SINK ENC-SUB-RI8
   RAX RCX MEM-AT ASM-SINK ENC-MOV-MR
   RCX UC-REG RSP UC-GREG MEM-OFF ASM-SINK ENC-MOV-MR
   at X64CODE:LBL,  R8 UC-REG UC-RIP MEM-OFF ASM-SINK ENC-MOV-MR ;

\ Row 4, rdi = DATA and rsi = the fault address: a fault in the page below the
\ data stack's base, FLOORREC-CELL set, resumes the thread at that entry, the
\ kernel's underdepth throw, as RESUME-AT, leaves it.
: DATA-RECOVER, ( -- )
   X64CODE:LBL X64CODE:LBL X64CODE:LBL {: next:label resume:label done:label :}
   RCX RDI FLOORREC-CELL MEM-OFF ASM-SINK ENC-MOV-RM
   RCX RCX ASM-SINK ENC-TEST-RR  C-E next JCC,
   RAX RDI STACK-ABI:BASE-CELL MEM-OFF ASM-SINK ENC-MOV-RM
   RAX RAX ASM-SINK ENC-TEST-RR  C-E next JCC,
   RAX STACK-ABI:PAGE-BYTES 1- >IMM32 ASM-SINK ENC-TEST-RI32  C-NE next JCC,
   RCX RSI ASM-SINK ENC-MOV-RR  RCX RAX ASM-SINK ENC-SUB-RR
   RCX STACK-ABI:PAGE-BYTES >IMM32 ASM-SINK ENC-ADD-RI32
   RCX STACK-ABI:PAGE-BYTES >IMM32 ASM-SINK ENC-CMP-RI32  C-B resume JCC,
   next X64CODE:LBL,  done JMP,
   resume X64CODE:LBL,
   R8 RDI FLOORREC-CELL MEM-OFF ASM-SINK ENC-MOV-RM
   RESUME-AT,
   FAULT-RESUME,
   done X64CODE:LBL, ;

\ Row 5: the three guarded VM stacks of the DATA at rdi, in crash.f's order.
: STACK-GUARDS, ( label label label -- ) {: dhit:label rhit:label lhit:label :}
   [: RAX RDI STACK-ABI:CAP-CELL MEM-OFF ASM-SINK ENC-ADD-RM ;]
   STACK-ABI:BASE-CELL dhit GUARD-CASE,
   [: RAX STACK-ABI:RETURN-BYTES >IMM32 ASM-SINK ENC-ADD-RI32 ;]
   STACK-ABI:RETURN-BASE-CELL rhit GUARD-CASE,
   [: RAX STACK-ABI:LOOP-BYTES >IMM32 ASM-SINK ENC-ADD-RI32 ;]
   STACK-ABI:LOOP-BASE-CELL lhit GUARD-CASE, ;

\ The dictionary base a stack record reads: the code region's when Habu code
\ faulted, 0 otherwise. The interrupted rbp stays in the ucontext.
: DICT-REG ( -- r64 ) RBP ;

\ A stack record's entry at the label, a VM stack's or the machine stack's:
\ Habu code faulted, so DICT-REG is the code region's.
: HIT, ( label -- )
   X64CODE:LBL,  DICT-REG REGION-REG ASM-SINK ENC-MOV-RR ;

\ rdi = DATA: with a catch frame in HND-CELL, the stack's message stored in
\ the REASON text cells as the kind's and a jump to `bounds`, the throw; with
\ none, on to `none`. It clobbers rax.
: BOUNDS, ( str label label -- ) {: msg:str none:label bounds:label :}
   X64CODE:LBL {: text:label :}
   RAX RDI HND-CELL MEM-OFF ASM-SINK ENC-MOV-RM
   RAX RAX ASM-SINK ENC-TEST-RR  C-E none JCC,
   RAX text MOVABS,  RAX RDI REASON-ABI:TEXT-A-OFF MEM-OFF ASM-SINK ENC-MOV-MR
   RAX msg STR:LEN IMM64,  RAX RDI REASON-ABI:TEXT-U-OFF MEM-OFF ASM-SINK ENC-MOV-MR
   bounds JMP,
   text msg X64CODE:DATA-AFTER ;

\ A stack's overflow record: `in` the word at the saved rip, read from the
\ records at DICT-REG, which the saved r14 counts; `at` the rip when DICT-REG
\ is 0 or no word holds it.
: STACK-RECORD, ( str -- ) {: t:str :}
   s" E-STACK-BOUNDS" t X64CRASH:FAULT-OPEN,
   X64ASM:RDI UC-REG UC-RIP X64ASM:MEM-OFF X64CODE:ASM-SINK X64ASM:ENC-MOV-RM
   X64ASM:RSI DICT-REG X64CODE:ASM-SINK X64ASM:ENC-MOV-RR
   X64ASM:RDX UC-REG ENGINE-GPR:X64-NDICT X64ASM:>R64 UC-GREG X64ASM:MEM-OFF X64CODE:ASM-SINK X64ASM:ENC-MOV-RM
   X64CRASH:FAULT-IN,
   FAULT-RECORD:CRS-HELP$ EXIT-STATUS:STACK-BOUNDS X64CRASH:FAULT-STOP, ;

\ Row 5 for the guard page hit at `hit`, rdi = DATA, which Habu code hit with
\ FAULT-MARK-CELL clear: the throw at `bounds`, or the record.
: STACK-HIT, ( str label label -- ) {: msg:str hit:label bounds:label :}
   X64CODE:LBL {: none:label :}
   hit X64CODE:LBL,  msg none bounds BOUNDS,
   none HIT,  msg STACK-RECORD, ;

\ rax = the code pc of row 2. It clobbers nothing else.
: CODE-PC, ( -- )
   X64CODE:LBL {: run:label :}
   RAX UC-REG UC-RIP MEM-OFF ASM-SINK ENC-MOV-RM
   RAX INFO-REG SI-ADDR MEM-OFF ASM-SINK ENC-CMP-RM  C-NE run JCC,
   RAX UC-REG RSP UC-GREG MEM-OFF ASM-SINK ENC-MOV-RM
   RAX RAX MEM-AT ASM-SINK ENC-MOV-RM
   RAX ASM-SINK ENC-DEC
   run X64CODE:LBL, ;

\ The routine at the label: rcx = the disp32 of the mark at the return point
\ in rax when its seven bytes lie in the image's text or the code region's
\ code, 0 otherwise. It keeps rax and clobbers rdx.
: MARK, ( label -- ) {: at:label :}
   X64CODE:LBL X64CODE:LBL {: in:label none:label :}
   at X64CODE:LBL,
   RCX R64>N >R32 {: ecx:r32 :}
   RCX RAX ASM-SINK ENC-MOV-RR  RCX TEXT-REG ASM-SINK ENC-SUB-RR
   RDX FIXED-LAYOUT:DATA-VA IMM64,
   RDX RDX TEXT-SIZE-CELL MEM-OFF ASM-SINK ENC-MOV-RM
   RDX MARK-BYTES >IMM8 ASM-SINK ENC-SUB-RI8
   RCX RDX ASM-SINK ENC-CMP-RR  C-BE in JCC,
   RCX RAX ASM-SINK ENC-MOV-RR  RCX REGION-REG ASM-SINK ENC-SUB-RR
   RCX DICT-SIZE >IMM32 ASM-SINK ENC-SUB-RI32
   RCX REGION DICT-SIZE - MARK-BYTES - >IMM32 ASM-SINK ENC-CMP-RI32  C-A none JCC,
   in X64CODE:LBL,
   ecx RAX MEM-AT ASM-SINK ENC-MOV32-RM
   RCX $FFFFFF >IMM32 ASM-SINK ENC-AND-RI32
   RCX MARK-NOP >IMM32 ASM-SINK ENC-CMP-RI32  C-NE none JCC,
   ecx RAX 3 MEM-OFF ASM-SINK ENC-MOV32-RM
   RET,
   none X64CODE:LBL,  RCX ZERO-REG,  RET, ;

\ rax = the code pc, which FAULT-AT-CELL keeps, rsi = the address, which
\ FAULT-ADDRESS-CELL keeps, and rcx = 0 for a jump, which picks the kind's
\ text; rdx, rdi and rbp are clobbered. A fetch's call
\ pushed its return point, the cell at the saved rsp; a #GP's, ff d0 at rip,
\ pushed none: the call's sp is the saved rsp, 8 above it for a fetch.
: OWNER-PC, ( label -- ) {: marks:label :}
   X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL
      {: call:label mark:label exec:label own:label done:label :}
   RDI UC-REG UC-RIP MEM-OFF ASM-SINK ENC-MOV-RM
   RSI INFO-REG SI-ADDR MEM-OFF ASM-SINK ENC-MOV-RM
   RDI RSI ASM-SINK ENC-CMP-RR  C-NE call JCC,
   RAX UC-REG RSP UC-GREG MEM-OFF ASM-SINK ENC-MOV-RM
   RAX RAX MEM-AT ASM-SINK ENC-MOV-RM
   RDI RAX ASM-SINK ENC-MOV-RR  RDI ASM-SINK ENC-DEC
   RBP CELL IMM32,
   mark JMP,
   call X64CODE:LBL,
   own HAS-ADDRESS,
   RCX RDI MEM-AT ASM-SINK ENC-MOVZX-8-RM
   RCX $FF >IMM32 ASM-SINK ENC-CMP-RI32  C-NE own JCC,            \ ff takes a modrm byte
   RCX RDI 1 MEM-OFF ASM-SINK ENC-MOVZX-8-RM
   RCX $D0 >IMM32 ASM-SINK ENC-CMP-RI32  C-NE own JCC,
   RSI UC-REG RAX UC-GREG MEM-OFF ASM-SINK ENC-MOV-RM
   RAX RDI 2 MEM-OFF ASM-SINK ENC-LEA
   RBP ZERO-REG,
   mark X64CODE:LBL,
   marks CALL,
   RDX RCX ASM-SINK ENC-MOV-RR  RDX 16 >IMM8 ASM-SINK ENC-SHR-RI8
   RDX EXEC-MARK >IMM32 ASM-SINK ENC-CMP-RI32  C-E exec JCC,
   RBP RBP ASM-SINK ENC-TEST-RR  C-NE own JCC,             \ a fetch
   RAX RDI ASM-SINK ENC-MOV-RR  RCX ZERO-REG,  done JMP,   \ a #GP at `call rax`: the jump to rsi
   exec X64CODE:LBL,
   RCX $FFFF >IMM32 ASM-SINK ENC-AND-RI32  RCX RBP ASM-SINK ENC-ADD-RR
   RAX UC-REG RSP UC-GREG MEM-OFF ASM-SINK ENC-MOV-RM
   RAX RAX RCX 1 0 MEM-IDX ASM-SINK ENC-MOV-RM
   RAX ASM-SINK ENC-DEC
   RCX ZERO-REG,
   done JMP,
   own X64CODE:LBL,
   RAX RDI ASM-SINK ENC-MOV-RR
   RSI INFO-REG SI-ADDR MEM-OFF ASM-SINK ENC-MOV-RM
   RCX UC-REG UC-RIP MEM-OFF ASM-SINK ENC-MOV-RM  RCX RSI ASM-SINK ENC-SUB-RR
   done X64CODE:LBL, ;

\ Row 2's test, from the saved registers, its code pc by CODE-PC,: falls
\ through when Habu code faulted and branches to `other` when other code did.
\ The crash handler's own code starts at `at`, and the handlers FAULT-STUBS,
\ lays out run from there to the instruction at `last`; MARK,'s routine is at
\ `marks`. Leaves rdi = DATA, the saved r13.
: HABU-CODE, ( label label label label -- )
   {: at:label last:label marks:label other:label :}
   X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL
      {: text:label region:label owned:label kept:label :}
   other ON-SIGNAL-STACK,
   RAX UC-REG RBASE-REG UC-GREG MEM-OFF ASM-SINK ENC-MOV-RM
   RAX RAX ASM-SINK ENC-TEST-RR  C-E other JCC,
   CODE-PC,
   RCX at MOVABS,  RAX RCX ASM-SINK ENC-CMP-RR  C-B text JCC,
   RCX last MOVABS,  RAX RCX ASM-SINK ENC-CMP-RR  C-BE other JCC,
   text X64CODE:LBL,
   RAX TEXT-REG ASM-SINK ENC-CMP-RR  C-B region JCC,
   RDI FIXED-LAYOUT:DATA-VA IMM64,
   RCX RDI TEXT-SIZE-CELL MEM-OFF ASM-SINK ENC-MOV-RM
   RCX TEXT-REG ASM-SINK ENC-ADD-RR
   RAX RCX ASM-SINK ENC-CMP-RR  C-B owned JCC,
   region X64CODE:LBL,
   RCX REGION-REG DICT-SIZE MEM-OFF ASM-SINK ENC-LEA
   RAX RCX ASM-SINK ENC-CMP-RR  C-B other JCC,
   RCX REGION-REG REGION MEM-OFF ASM-SINK ENC-LEA
   RAX RCX ASM-SINK ENC-CMP-RR  C-AE other JCC,
   owned X64CODE:LBL,
   RAX UC-REG UC-RIP MEM-OFF ASM-SINK ENC-MOV-RM
   RAX INFO-REG SI-ADDR MEM-OFF ASM-SINK ENC-CMP-RM  C-NE kept JCC,
   RAX UC-REG RSP UC-GREG MEM-OFF ASM-SINK ENC-MOV-RM
   RAX RAX MEM-AT ASM-SINK ENC-MOV-RM
   marks CALL,  RCX 16 >IMM8 ASM-SINK ENC-SHR-RI8
   RCX FOREIGN-MARK >IMM32 ASM-SINK ENC-CMP-RI32  C-E other JCC,
   kept X64CODE:LBL,
   RDI UC-REG RBASE-REG UC-GREG MEM-OFF ASM-SINK ENC-MOV-RM ;

\ The throw of a fault, rdi = DATA and rsp at the handler's entry: for a
\ memory fault, row 6's, of MEMORY-FAULT with its kind by OWNER-PC,, a read or
\ write or a jump, and the address noted in its record; for a stack's
\ overflow, row 1's and row 5's, of STACK-BOUNDS with the kind BOUNDS, stored,
\ the stack's message, and the help. The mark; the kind's text stated under k,
\ the number of the throw LFAULTREC begins; k, the address, the record's code
\ address and its word's record kept in the FAULT- cells; the record, from
\ that one scan FAULT-IN, makes; then the saved rax = the code and the saved
\ rip = LFAULTREC, and FAULT-RESUME, resumes the thread there. DATA is reread
\ from the saved r13 once the record's parts clobber rdi. MARK,'s routine is
\ at the label.
: FAULT-THROW, ( bool label -- ) {: fault:bool marks:label :}
   X64CODE:LBL X64CODE:LBL X64CODE:LBL {: rw:label jump:label put:label :}
   s" a read or write faulted" {: rw-text:str :}
   s" a jump to an address holding no code" {: jump-text:str :}
   fault if EXIT-STATUS:MEMORY-FAULT else EXIT-STATUS:STACK-BOUNDS then {: code:n :}
   fault if s" E-MEMORY-FAULT" else s" E-STACK-BOUNDS" then {: err:str :}
   fault if s" " else FAULT-RECORD:CRS-HELP$ then {: help:str :}
   fault if rw rw-text X64CODE:DATA-AFTER  jump jump-text X64CODE:DATA-AFTER then
   RAX 1 IMM64,  RAX RDI FAULT-MARK-CELL MEM-OFF ASM-SINK ENC-MOV-MR
   RAX RDI THROWS-CELL MEM-OFF ASM-SINK ENC-MOV-RM  RAX ASM-SINK ENC-INC
   RAX RDI FAULT-THROW-CELL MEM-OFF ASM-SINK ENC-MOV-MR
   RAX RDI TEXT-STAMP-CELL MEM-OFF ASM-SINK ENC-MOV-MR
   RAX RDI TEXT-ORIGIN-CELL MEM-OFF ASM-SINK ENC-MOV-MR
   RAX code IMM64,
   RAX RDI REASON-ABI:CODE-OFF MEM-OFF ASM-SINK ENC-MOV-MR
   err s" " X64CRASH:FAULT-OPEN,
   marks OWNER-PC,
   RDX UC-REG RBASE-REG UC-GREG MEM-OFF ASM-SINK ENC-MOV-RM
   RSI RDX FAULT-ADDRESS-CELL MEM-OFF ASM-SINK ENC-MOV-MR
   RAX RDX FAULT-AT-CELL MEM-OFF ASM-SINK ENC-MOV-MR
   RAX ASM-SINK ENC-PUSH  RSI ASM-SINK ENC-PUSH
   RDI UC-REG RBASE-REG UC-GREG MEM-OFF ASM-SINK ENC-MOV-RM
   fault if
      RSI rw MOVABS,  RDX rw-text STR:LEN IMM32,
      RCX RCX ASM-SINK ENC-TEST-RR  C-NE put JCC,
      RSI jump MOVABS,  RDX jump-text STR:LEN IMM32,
      put X64CODE:LBL,
      RSI RDI REASON-ABI:TEXT-A-OFF MEM-OFF ASM-SINK ENC-MOV-MR
      RDX RDI REASON-ABI:TEXT-U-OFF MEM-OFF ASM-SINK ENC-MOV-MR
   else
      RSI RDI REASON-ABI:TEXT-A-OFF MEM-OFF ASM-SINK ENC-MOV-RM
      RDX RDI REASON-ABI:TEXT-U-OFF MEM-OFF ASM-SINK ENC-MOV-RM
   then
   X64CRASH:FAULT-PUT,
   RSI ASM-SINK ENC-POP
   fault if s" address" RSI X64CRASH:FAULT-ADDRESS, then
   RDI ASM-SINK ENC-POP
   RSI REGION-REG ASM-SINK ENC-MOV-RR
   RDX UC-REG ENGINE-GPR:X64-NDICT >R64 UC-GREG MEM-OFF ASM-SINK ENC-MOV-RM
   X64CRASH:FAULT-IN,
   RAX UC-REG RBASE-REG UC-GREG MEM-OFF ASM-SINK ENC-MOV-RM
   RCX RAX FAULT-OWNER-CELL MEM-OFF ASM-SINK ENC-MOV-MR
   help X64CRASH:FAULT-KEEP,
   RAX code IMM64,
   RAX UC-REG RAX UC-GREG MEM-OFF ASM-SINK ENC-MOV-MR
   R8 LFAULTREC @ >LABEL MOVABS,
   RESUME-AT,
   FAULT-RESUME, ;

\ Rows 0 to 6 of the handler's list. The crash handler's own code is [at,
\ rest) and the handlers FAULT-STUBS, lays out run from at to the
\ instruction at last; only a fault that passes row 2 has the saved r13 read,
\ as its DATA. What is not Habu code's, and a fault while one is delivered, goes
\ to theirs, but for the machine stack's overflow, which keeps its record.
: GUARDS, ( label label label label label -- )
   {: raise:label at:label rest:label last:label theirs:label :}
   X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL
      {: other:label fault:label code:label marks:label throw:label :}
   X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL
      {: dhit:label rhit:label lhit:label mhit:label bounds:label :}
   X64CODE:LBL X64CODE:LBL X64CODE:LBL {: min:label mat:label mrec:label :}
   RAX UC-REG UC-RIP MEM-OFF ASM-SINK ENC-MOV-RM
   RCX at MOVABS,  RAX RCX ASM-SINK ENC-CMP-RR  C-B other JCC,
   RCX rest MOVABS,  RAX RCX ASM-SINK ENC-CMP-RR  C-B raise JCC,
   other X64CODE:LBL,
   theirs fault FAULT-KIND,
   fault X64CODE:LBL,
   \ The machine stack by the saved rsp alone: it needs no DATA. A fetch is
   \ no stack's.
   RAX UC-REG UC-RIP MEM-OFF ASM-SINK ENC-MOV-RM
   RAX INFO-REG SI-ADDR MEM-OFF ASM-SINK ENC-CMP-RM  C-E code JCC,
   RAX INFO-REG SI-ADDR MEM-OFF ASM-SINK ENC-MOV-RM
   RAX UC-REG RSP UC-GREG MEM-OFF ASM-SINK ENC-SUB-RM
   RAX STACK-ABI:MACHINE-REACH >IMM32 ASM-SINK ENC-ADD-RI32       \ fault - rsp + reach
   RAX STACK-ABI:MACHINE-REACH 2 * >IMM32 ASM-SINK ENC-CMP-RI32  C-B mhit JCC,
   code X64CODE:LBL,
   at last marks theirs HABU-CODE,
   RAX RDI FAULT-MARK-CELL MEM-OFF ASM-SINK ENC-MOV-RM
   RAX RAX ASM-SINK ENC-TEST-RR  C-NE theirs JCC,
   RSI INFO-REG SI-ADDR MEM-OFF ASM-SINK ENC-MOV-RM
   RAX UC-REG UC-RIP MEM-OFF ASM-SINK ENC-MOV-RM
   RAX RSI ASM-SINK ENC-CMP-RR  C-E throw JCC,       \ a fetch is no stack's
   DATA-RECOVER,
   dhit rhit lhit STACK-GUARDS,
   throw X64CODE:LBL,  true marks FAULT-THROW,
   bounds X64CODE:LBL,  false marks FAULT-THROW,
   FAULT-RECORD:CRS-DATA$ dhit bounds STACK-HIT,
   FAULT-RECORD:CRS-RET$ rhit bounds STACK-HIT,
   FAULT-RECORD:CRS-LOOP$ lhit bounds STACK-HIT,
   mhit X64CODE:LBL,
   at last marks mat HABU-CODE,
   \ Windows uses up the machine stack's guard page on its overflow, so a
   \ caught one would leave the thread's next overflow unnamed.
   HB-TARGET-WINDOWS? 0= if
      RAX RDI FAULT-MARK-CELL MEM-OFF ASM-SINK ENC-MOV-RM
      RAX RAX ASM-SINK ENC-TEST-RR  C-NE min JCC,
      FAULT-RECORD:CRS-MACHINE$ min bounds BOUNDS,
   then
   min HIT,  mrec JMP,
   mat X64CODE:LBL,  DICT-REG ZERO-REG,
   mrec X64CODE:LBL,  FAULT-RECORD:CRS-MACHINE$ STACK-RECORD,
   marks MARK, ;

\ One code line: the cell at the saved rip plus `off`, in memory order, when
\ all eight of its bytes lie in the code region at REGION-REG; 0 otherwise.
: CODE-LINE, ( n label -- ) {: off:n hex:label :}
   X64CODE:LBL {: print:label :}
   RSI UC-REG UC-RIP MEM-OFF ASM-SINK ENC-MOV-RM
   RSI RSI off MEM-OFF ASM-SINK ENC-LEA
   RCX RSI ASM-SINK ENC-MOV-RR  RCX REGION-REG ASM-SINK ENC-SUB-RR
   RAX ZERO-REG,
   RCX REGION CELL - >IMM32 ASM-SINK ENC-CMP-RI32  C-A print JCC,
   RAX RSI MEM-AT ASM-SINK ENC-MOV-RM
   print X64CODE:LBL,
   hex MEMORY-ORDER PRINT, ;

\ The dump: HEAD$ from the label, the signal, the registers, rip and the three
\ code lines, then, from the raise label, FAULT-DIE, with the restorer label.
: DUMP, ( label label label label -- ) {: head:label hex:label rest:label raise:label :}
   X64ASM:RDI STDERR IMM64,  X64ASM:RSI head X64CODE:MOVABS,  X64ASM:RDX HEAD$ STR:LEN IMM64,  OS-WRITE,
   X64ASM:RAX SIG-REG X64CODE:ASM-SINK X64ASM:ENC-MOV-RR  hex VALUE-ORDER PRINT,
   16 0 ?do
      RAX UC-REG i >R64 UC-GREG MEM-OFF ASM-SINK ENC-MOV-RM  hex VALUE-ORDER PRINT,
   loop
   RAX UC-REG UC-RIP MEM-OFF ASM-SINK ENC-MOV-RM  hex VALUE-ORDER PRINT,
   REGION-REG TEXT-REG REGION-FROM-TEXT MEM-OFF ASM-SINK ENC-LEA
   CELL negate hex CODE-LINE,  0 hex CODE-LINE,  CELL hex CODE-LINE,
   raise X64CODE:LBL,
   rest FAULT-DIE, ;

\ The crash handler's printer, which the breakpoint handler calls too.
variable HEX-AT

\ The crash handler's dump, which an entry that ran CRASH-ENTRY, may jump to.
variable DUMP-AT

\ What every entry to the crash handler's code runs first: GUARDS, and the
\ dump read its registers.
: CRASH-ENTRY, ( -- )
   FAULT-ENTRY,
   TEXT-REG TEXT-BASE,
   REGION-REG TEXT-REG REGION-FROM-TEXT MEM-OFF ASM-SINK ENC-LEA ;

\ Binds the handler at at, then the printer; rest is Linux's restorer or the end
\ of Windows' handler code, last the end of the handlers FAULT-STUBS, lays out.
: CRASH-HANDLER, ( label label label -- ) {: at:label rest:label last:label :}
   X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL
      {: dump:label raise:label hex:label head:label :}
   hex HEX-AT !  dump DUMP-AT !
   at X64CODE:LBL,
   CRASH-ENTRY,
   raise at rest last  dump raise NOT-OURS  GUARDS,
   dump X64CODE:LBL,
   head hex rest raise DUMP,
   hex HEX-LINE,
   head HEAD$ X64CODE:DATA-AFTER ;

;using
;using
;package
