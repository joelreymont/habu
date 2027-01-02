\ kernel-x64.f - the x86-64 engine's primitive bodies (package X64KERNEL): the
\ twins of habu1.f's bodies for the entries of src/habu/prims.f, written through
\ X64ASM and registered in src/habu/primitive-registry.f as habu1.f FPRIM does.
\ The kernel object contains startup, helpers and primitive entries; the common
\ linker places it beside compiled Habu code in ELF text. REGION holds
\ newly compiled code, and the top of DATA the dictionary. Tests:
\ test/compiler/x86-64-link-run.f.
require src/core/exit-status.f
require src/lib/vector.f
require src/lib/string.f
require src/core/does-clause.f
require src/core/util.f
require src/core/sha256.f
require src/core/engine-error.f
require src/habu/layout.f
require src/habu/wl.f
require src/habu/address-cells.f
require src/habu/stack-abi.f
require src/habu/fnv.f
require src/habu/primitive-registry.f
require src/habu/boot-x64.f
require src/habu/code.f
HB-TARGET-LINUX? [if]
   require src/os/linux-x86-64/boot.f
[then]
HB-TARGET-WINDOWS? [if]
   require src/os/windows-x86-64/boot.f
[then]
require src/habu/crash-x64.f
require src/habu/data-claims.f
require src/habu/code-span.f
require src/arch/x86-64/asm.f
require src/arch/x86-64/float.f
require src/arch/x86-64/icode.f
require src/arch/x86-64/rt.f
HB-TARGET-LINUX? [if]
   require src/os/linux-x86-64/sys.f
[then]
HB-TARGET-WINDOWS? [if]
   require src/os/windows-x86-64/sys.f
[then]
require src/os/fixed-layout.f
require src/os/linux/elf.f
require src/compiler/fixed-body.f
require src/habu/fault-record.f

package X64KERNEL
using X64ASM
using X64CODE
using X64RT
using FIXED-LAYOUT   \ the guard
EXPORT BOOT:DICT-RECORDS
EXPORT CODE:START-CELL
EXPORT CODE:END-CELL
EXPORT CODE:RESERVE

public

variable FLOORREC-ENTRY
variable FLOORREC-PENDING
variable UNCAUGHT-ENTRY
: UNCAUGHT-LBL ( -- label ) UNCAUGHT-ENTRY @ >LABEL ;
: FLOORREC-LBL ( -- label ) FLOORREC-ENTRY @ >LABEL ;
: FLOORREC-NEW ( -- label )
   X64CODE:LBL dup LABEL>N FLOORREC-ENTRY !
   true FLOORREC-PENDING ! ;

\ The DATA claims place the dictionary for the host's DATA-SIZE, which differs
\ from the target's on a macOS host: check them with the target's.
FIXED-LAYOUT:DATA-SIZE DATA-CLAIMS:DICT-ASSERT

\ Every CP is a multiple of the code slot.
16 constant CODE-SLOT

private

EXPORT REASON-ABI:HOLDS-CELL

2 constant STDERR

: DATA-REG ( -- r64 ) ENGINE-GPR:X64-RBASE >R64 ;
: SHARED-DATA, ( r64 -- ) FIXED-LAYOUT:DATA-VA IMM64, ;

: CELL@, ( r64 n -- )
   {: r:r64 off:n :}
   r DATA-REG off MEM-OFF ASM-SINK ENC-MOV-RM ;
: CELL!, ( r64 n -- )
   {: r:r64 off:n :}
   r DATA-REG off MEM-OFF ASM-SINK ENC-MOV-MR ;

: EXIT-GROUP, ( n -- ) {: rc:n :} RDI rc IMM32,  OS-EXIT, ;

: SAME? ( r64 r64 -- bool ) R64>N swap R64>N = ;

\ The helpers' labels, set by HELPERS, in the stream it emits them into.
variable DPBAD-CELL
variable OVERLAY-DIE-CELL
variable SCOPE-SEED-CELL
variable SCOPE-SEED-END-CELL
variable SCOPE-KIND-CELL
variable SAMPLE-ENTRY-CELL
variable SAMPLE-RESTORER-CELL
variable SAMPLE-END-CELL
variable REWIND-CP-CELL
variable REWIND-NDICT-CELL
: DPBAD-LBL ( -- label ) DPBAD-CELL @ >LABEL ;
: OVERLAY-DIE-LBL ( -- label ) OVERLAY-DIE-CELL @ >LABEL ;
: SCOPE-SEED-LBL ( -- label ) SCOPE-SEED-CELL @ >LABEL ;
: SCOPE-SEED-END-LBL ( -- label ) SCOPE-SEED-END-CELL @ >LABEL ;
: SCOPE-KIND-LBL ( -- label ) SCOPE-KIND-CELL @ >LABEL ;
: SAMPLE-ENTRY-LBL ( -- label ) SAMPLE-ENTRY-CELL @ >LABEL ;
: SAMPLE-RESTORER-LBL ( -- label ) SAMPLE-RESTORER-CELL @ >LABEL ;
: SAMPLE-END-LBL ( -- label ) SAMPLE-END-CELL @ >LABEL ;
: REWIND-CP-LBL ( -- label ) REWIND-CP-CELL @ >LABEL ;
: REWIND-NDICT-LBL ( -- label ) REWIND-NDICT-CELL @ >LABEL ;
: EXIT-HOOK-LBL ( -- label ) X64BOOT:LEXITHOOK @ >LABEL ;

\ On the condition, call a helper that never returns: (DPBAD), (OVERLAY-DIE) or
\ (X64-SEAL-TRAP). The call leaves a return into the calling body at [rsp], so
\ the body must hold a frame record (FPRIM); the inverse branch passes over it.
: CALL-IF, ( condition label -- ) {: c:condition helper:label :}
   X64CODE:LBL {: past:label :}
   c X64ASM:CONDITION>N 1 xor X64ASM:>CONDITION past X64CODE:JCC,
   helper X64CODE:CALL,
   past X64CODE:LBL, ;

\ A BODY'S CONTRACT. r13 is DATA, rbx the data stack, r14 and r15 the other VM
\ registers and r12 the loop index, which each body restores before it returns;
\ rax rcx rdx rsi rdi and r8-r11 are scratch. A body is entered by `call` and
\ leaves by the `ret` PRIM appends. A body that pushes, moves rsp or calls is
\ an FPRIM's, whose frame record spans it; no body writes rbp otherwise.
\
\ The row being registered. Every body registers under a name src/habu/prims.f
\ specifies: SPEC-CHECK checks each body, and ENGINE-PRIMS:COMPLETE rejects a
\ specified row that no body answered.
TYPED-VARIABLE ROW-NAME str SCRATCH-ONLY
: ROW$ ( -- str ) ROW-NAME @ ;

: ROW-OPEN ( str -- )
   ROW-NAME !
   ROW$ ENGINE-PRIMS:SPEC-CHECK ;

\ The record spans [first, last): the body, the ret after it and the code past
\ the ret, and a framed body's frame record around the body.
: EMIT-ROW ( bool [ -- ] [ -- ] -- )
   {: framed:bool body past :}
   X64CODE:LBL X64CODE:LBL {: first:label last:label :}
   ROW$ first last ENGINE-PRIMS:ADD drop
   first X64CODE:LBL,
   framed if RECORD-OPEN, then
   body execute
   framed if RECORD-CLOSE, then
   X64CODE:RET,  past execute
   last X64CODE:LBL,  X64CODE:DATA-AFTER, ;

\ FPRIM, with the code past the body's ret, which the body's jumps reach.
: FPRIM-PAST ( str [ -- ] [ -- ] -- )
   {: name:str body past :}
   name ROW-OPEN
   true body past EMIT-ROW ;

\ FPRIM for a body that rejects at the label it takes: the line text, exit
\ EXIT-STATUS:SEAL-VIOLATION.
: REJECTING ( str str [ label -- ] -- )
   X64CODE:LBL {: name:str text:str body bad:label :}
   name
   [: bad body execute ;]
   [: bad X64CODE:LBL,
      text EXIT-STATUS:SEAL-VIOLATION X64CRASH:DIE-LINE-LEAVE, ;]
   FPRIM-PAST ;

: STDERR-WRITE, ( label n -- ) {: msg:label len:n :}
   RDI STDERR IMM32,  RSI msg MOVABS,  RDX len IMM32,  OS-WRITE, ;

: STDERR-EXIT, ( str n -- ) {: t:str rc:n :}
   X64CODE:LBL {: msg:label :}
   msg t STR:LEN STDERR-WRITE,
   rc EXIT-GROUP,
   msg t X64CODE:DATA-AFTER ;

public

: PRIM ( str [ -- ] -- )
   {: name:str body :}
   name ROW-OPEN
   false body [: ;] EMIT-ROW ;

\ PRIM for a body that pushes, moves rsp or calls: its frame record spans the
\ body, which leaves by the record's close.
: FPRIM ( str [ -- ] -- )
   [: ;] FPRIM-PAST ;

: ENTRY-LABEL ( str -- label ) {: name:str :}
   ENGINE-PRIMS:COUNT 0 ?do
      i ENGINE-PRIMS:NAME$ name STR:= if
         i ENGINE-PRIMS:FIRST-LABEL unloop exit
      then
   loop
   s" x64kernel: no registered body named " type name type cr
   s" x64kernel: ENTRY-LABEL names no registered body" EXIT-STATUS:INTERNAL die ;

\ A code address, RX, becomes its RW alias for an engine store. Addresses
\ stored in records, code and DATA remain RX identities. No scratch register
\ is needed and no page changes protection while a task can execute it.
: WRITE-ALIAS, ( r64 -- )
   DATA-REG REGION-ALIAS:DELTA-CELL MEM-OFF ASM-SINK ENC-ADD-RM ;

private

\ The twin of habu1.f OVERLAY-EMIT:GUARD,, which states the rule. It clobbers
\ rax and the flags.
: OVERLAY-GUARD, ( -- )
   RAX REPLAY-SCOPE:LATCH CELL@,
   RAX RAX ASM-SINK ENC-TEST-RR  C-NE OVERLAY-DIE-LBL CALL-IF, ;

\ The machine-stack frame DIAG-U, writes digits into: room for any cell's.
CELL 4 * constant DIAG-BYTES

\ rax as unsigned decimal on fd 2, no newline: the twin of habu2.f LDIAGU,
\ which a rejection with a count to state calls instead of `u.`, since a
\ diagnostic never leaves through the output device. It clobbers rax rcx rdx
\ rsi rdi r11 and keeps r8.
: DIAG-U, ( -- )
   RSP DIAG-BYTES >IMM8 ASM-SINK ENC-SUB-RI8
   RSI RSP DIAG-BYTES MEM-OFF ASM-SINK ENC-LEA
   DIGITS,
   RDX RSP DIAG-BYTES MEM-OFF ASM-SINK ENC-LEA
   RDX RSI ASM-SINK ENC-SUB-RR
   RDI STDERR IMM32,  OS-WRITE,
   RSP DIAG-BYTES >IMM8 ASM-SINK ENC-ADD-RI8 ;

\ A code address is always sixteen hexadecimal digits on the error output.
: DIAG-HEX, ( -- )
   X64CODE:LBL X64CODE:LBL {: next:label digit:label :}
   RSP 16 >IMM8 ASM-SINK ENC-SUB-RI8
   RSI RSP 16 MEM-OFF ASM-SINK ENC-LEA  RCX 16 IMM32,
   next X64CODE:LBL,
   RSI ASM-SINK ENC-DEC
   RDX RAX ASM-SINK ENC-MOV-RR
   RDX 15 >IMM8 ASM-SINK ENC-AND-RI8
   RDX [char] 0 >IMM8 ASM-SINK ENC-ADD-RI8
   RDX [char] 9 >IMM8 ASM-SINK ENC-CMP-RI8  C-BE digit JCC,
   RDX 39 >IMM8 ASM-SINK ENC-ADD-RI8
   digit X64CODE:LBL,
   RDX R64>N >R8 RSI MEM-AT ASM-SINK ENC-MOV8-MR
   RAX 4 >IMM8 ASM-SINK ENC-SHR-RI8
   RCX ASM-SINK ENC-DEC  C-NE next JCC,
   RDI STDERR IMM32,  RDX 16 IMM32,  OS-WRITE,
   RSP 16 >IMM8 ASM-SINK ENC-ADD-RI8 ;

\ Only an input buffer inside the file's owned bytes has a file line.
: SOURCE-LINE, ( label label -- )
   {: noline:label colon:label :}
   X64CODE:LBL X64CODE:LBL X64CODE:LBL
   {: scan:label next:label line:label :}
   R9 SRCLOC:OWNED-CELL CELL@,
   R9 R9 ASM-SINK ENC-TEST-RR  C-E noline JCC,
   R10 SRCLOC:INB-CELL CELL@,
   R10 R9 ASM-SINK ENC-CMP-RR  C-B noline JCC,
   R10 SRCLOC:OWNEDLEN-CELL CELL@,
   R10 R9 ASM-SINK ENC-ADD-RR
   RAX INE-CELL CELL@,
   RAX R10 ASM-SINK ENC-CMP-RR  C-A noline JCC,
   R10 INP-CELL CELL@,  R8 1 IMM32,
   scan X64CODE:LBL,
   R9 R10 ASM-SINK ENC-CMP-RR  C-AE line JCC,
   RAX R9 MEM-AT ASM-SINK ENC-MOVZX-8-RM
   RAX STR:LF >IMM8 ASM-SINK ENC-CMP-RI8  C-NE next JCC,
   R8 ASM-SINK ENC-INC
   next X64CODE:LBL,  R9 ASM-SINK ENC-INC  scan JMP,
   line X64CODE:LBL,
   colon 1 STDERR-WRITE,
   RAX R8 ASM-SINK ENC-MOV-RR  DIAG-U, ;

: SOURCE-PLACE, ( -- )
   X64CODE:LBL X64CODE:LBL X64CODE:LBL
   {: done:label noline:label colon:label :}
   RDX SRCLOC:PATHLEN-CELL CELL@,
   RDX RDX ASM-SINK ENC-TEST-RR  C-E done JCC,
   RSI SRCLOC:PATH-CELL CELL@,
   RDI STDERR IMM32,  OS-WRITE,
   noline colon SOURCE-LINE,
   noline X64CODE:LBL,  colon 2 STDERR-WRITE,
   colon s" : " X64CODE:DATA-AFTER
   done X64CODE:LBL, ;

\ The index at HIDXP-CELL is keyed on the folded name's hash and the wid. A
\ re-key leaves the old slot.

public

\ A dictionary record's cells, from its start at DBASE + index * DREC: the code
\ cell, the flags or'd with the name's length (DNAME-LEN-MASK), the name
\ inline up to DNAME-INL bytes or, with DNAME-EXT, a pointer to its bytes, and
\ the wid.
0 constant REC-CODE
16 constant REC-FLAGS
24 constant REC-NAME
40 constant REC-WID

private

$41 constant FOLD-FIRST                \ A
$5A constant FOLD-LAST                 \ Z
$20 constant FOLD-BIT

\ DBASE, the first record's address, is DATA's DBASE-CELL.
: DBASE-AT ( -- mem ) DATA-REG DBASE-CELL MEM-OFF ;
: DBASE@, ( r64 -- ) DBASE-CELL CELL@, ;
: NDICT-REG ( -- r64 ) ENGINE-GPR:X64-NDICT >R64 ;
: CP-REG ( -- r64 ) ENGINE-GPR:X64-CP >R64 ;

\ When the cell is nonzero, an E-TASK-COMPILE record naming the row, its note
\ `in` the word whose code holds the return address, and the exit; else only
\ rax and flags change. It runs inside the row's frame record, so the return
\ address is at [rbp+8].
: MUTATION-GUARD, ( str str str n -- )
   {: p:str r:str h:str cell:n :}
   X64CODE:LBL {: ok:label :}
   X64ASM:RAX cell CELL@,
   X64ASM:RAX X64ASM:RAX X64CODE:ASM-SINK X64ASM:ENC-TEST-RR  X64ASM:C-E ok X64CODE:JCC,
   s" E-TASK-COMPILE"  p r FAULT-RECORD:GUARD-MSG$  X64CRASH:FAULT-OPEN,
   X64ASM:RDI X64ASM:RBP CELL X64ASM:MEM-OFF X64CODE:ASM-SINK X64ASM:ENC-MOV-RM
   X64ASM:RSI DBASE@,
   X64CRASH:FAULT-IN,
   h EXIT-STATUS:TASK-COMPILE X64CRASH:FAULT-STOP,
   ok X64CODE:LBL, ;

\ The main thread alone defines and allots: a task's or callback's DATA holds
\ a TCB in TASK-TCB-CELL.
: TASK-GUARD, ( str -- )
   FAULT-RECORD:TASK-GUARD$ FAULT-RECORD:TASK-GUARD-HELP$
   TASK-TCB-CELL MUTATION-GUARD, ;

variable FIND-CELL
variable FIND-PAIR-CELL
variable FIND-SCAN-CELL
variable BUILD-CELL
variable ADD-CELL
variable REKEY-CELL
variable HEAD-ROW-CELL
: FIND-LBL ( -- label ) FIND-CELL @ >LABEL ;
: FIND-PAIR-LBL ( -- label ) FIND-PAIR-CELL @ >LABEL ;
: FIND-SCAN-LBL ( -- label ) FIND-SCAN-CELL @ >LABEL ;
: BUILD-LBL ( -- label ) BUILD-CELL @ >LABEL ;
: ADD-LBL ( -- label ) ADD-CELL @ >LABEL ;
: REKEY-LBL ( -- label ) REKEY-CELL @ >LABEL ;
: HEAD-ROW-LBL ( -- label ) HEAD-ROW-CELL @ >LABEL ;

: FOLD, ( r64 -- ) {: r:r64 :}
   X64CODE:LBL {: done:label :}
   r FOLD-FIRST >IMM8 ASM-SINK ENC-CMP-RI8  C-B done JCC,
   r FOLD-LAST >IMM8 ASM-SINK ENC-CMP-RI8  C-A done JCC,
   r FOLD-BIT >IMM8 ASM-SINK ENC-OR-RI8
   done X64CODE:LBL, ;

: HASH-START, ( r64 r64 -- ) {: h:r64 prime:r64 :}
   h FNV:BASIS IMM64,
   prime FNV:PRIME IMM64, ;

: HASH-STEP, ( r64 r64 r64 -- ) {: h:r64 byte:r64 prime:r64 :}
   byte FOLD,
   h byte ASM-SINK ENC-XOR-RR
   h prime ASM-SINK ENC-IMUL-RR ;

: HASH-SPAN, ( r64 r64 r64 r64 r64 r64 -- )
   {: name:r64 len:r64 h:r64 cur:r64 byte:r64 prime:r64 :}
   X64CODE:LBL X64CODE:LBL {: next:label done:label :}
   cur ZERO-REG,
   next X64CODE:LBL,
   cur len ASM-SINK ENC-CMP-RR  C-GE done JCC,
   byte name cur 1 0 MEM-IDX ASM-SINK ENC-MOVZX-8-RM
   h byte prime HASH-STEP,
   cur ASM-SINK ENC-INC
   next JMP,
   done X64CODE:LBL, ;

\ h = the FNV-1a hash of the folded name.
: HASH, ( r64 r64 r64 r64 r64 r64 -- )
   {: name:r64 len:r64 h:r64 cur:r64 byte:r64 prime:r64 :}
   h prime HASH-START,
   name len h cur byte prime HASH-SPAN, ;

\ h = the hash of `first:name`, of name alone when flen is 0.
: HASH-PAIR, ( r64 r64 r64 r64 r64 r64 r64 r64 -- )
   {: first:r64 flen:r64 name:r64 len:r64 h:r64 cur:r64 byte:r64 prime:r64 :}
   X64CODE:LBL {: second:label :}
   h prime HASH-START,
   first flen h cur byte prime HASH-SPAN,
   flen flen ASM-SINK ENC-TEST-RR  C-E second JCC,
   byte $3A IMM32,  h byte prime HASH-STEP,
   second X64CODE:LBL,
   name len h cur byte prime HASH-SPAN, ;

\ mask = the slot count less 1 of the table at rax, h = the first slot of hash
\ h's chain in wid, the product's top bits: a shift by cl counts modulo 64, so
\ not bsr shifts by 64 less the count's log. Clobbers tmp, which may be rax, and
\ rcx, which may be wid.
: SLOT, ( r64 r64 r64 r64 -- ) {: h:r64 wid:r64 tmp:r64 mask:r64 :}
   mask RAX MEM-AT ASM-SINK ENC-MOV-RM
   h wid ASM-SINK ENC-XOR-RR
   tmp HIDX-MIX IMM64,
   h tmp ASM-SINK ENC-IMUL-RR
   RCX mask ASM-SINK ENC-BSR  RCX ASM-SINK ENC-NOT
   h ASM-SINK ENC-SHR-CL ;

: NEXT-SLOT, ( r64 r64 -- ) {: slot:r64 mask:r64 :}
   slot ASM-SINK ENC-INC
   slot mask ASM-SINK ENC-AND-RR ;

: SLOT@, ( r64 r64 -- ) {: dst:r64 slot:r64 :}
   RAX DATA-REG HIDXP-CELL MEM-OFF ASM-SINK ENC-MOV-RM
   dst R64>N >R32 RAX slot 4 CELL MEM-IDX ASM-SINK ENC-MOV32-RM ;

: ROW, ( r64 -- ) {: r:r64 :}
   r r DREC >IMM8 ASM-SINK ENC-IMUL-RRI8
   r DBASE-AT ASM-SINK ENC-ADD-RM ;

: NAME-LEN, ( r64 r64 r64 -- ) {: row:r64 dst:r64 tmp:r64 :}
   dst row REC-FLAGS MEM-OFF ASM-SINK ENC-MOV-RM
   tmp DNAME-LEN-MASK IMM64,
   dst tmp ASM-SINK ENC-AND-RR ;

: NAME-AT, ( r64 r64 r64 -- ) {: row:r64 dst:r64 tmp:r64 :}
   X64CODE:LBL {: inline:label :}
   dst row REC-NAME MEM-OFF ASM-SINK ENC-LEA
   tmp DNAME-EXT IMM64,
   tmp row REC-FLAGS MEM-OFF ASM-SINK ENC-TEST-MR  C-E inline JCC,
   dst row REC-NAME MEM-OFF ASM-SINK ENC-MOV-RM
   inline X64CODE:LBL, ;

\ A compare of `len` bytes, exact when rdx is the types wordlist, else folded:
\ a mismatch jumps to `miss`, a match falls through.
: SAME-NAME, ( r64 r64 r64 r64 r64 r64 label -- )
   {: a:r64 b:r64 len:r64 cur:r64 x:r64 y:r64 miss:label :}
   X64CODE:LBL X64CODE:LBL X64CODE:LBL {: next:label done:label exact:label :}
   cur ZERO-REG,
   next X64CODE:LBL,
   cur len ASM-SINK ENC-CMP-RR  C-GE done JCC,
   x a cur 1 0 MEM-IDX ASM-SINK ENC-MOVZX-8-RM
   y b cur 1 0 MEM-IDX ASM-SINK ENC-MOVZX-8-RM
   RDX DATA-REG BOOT:TYPES-WL-CELL MEM-OFF ASM-SINK ENC-CMP-RM  C-E exact JCC,
   x FOLD,  y FOLD,
   exact X64CODE:LBL,
   x y ASM-SINK ENC-CMP-RR  C-NE miss JCC,
   cur ASM-SINK ENC-INC
   next JMP,
   done X64CODE:LBL, ;

\ An entry's end ( rax = answer ): a global miss asks WL:PRIMITIVES by `entry`,
\ then the frame record FIND-PAIR-LBL opened closes.
: RETRY, ( label -- ) {: entry:label :}
   X64CODE:LBL {: done:label :}
   RAX RAX ASM-SINK ENC-TEST-RR  C-NE done JCC,
   RDX DATA-REG BOOT:GLOBAL-WL-CELL MEM-OFF ASM-SINK ENC-CMP-RM  C-NE done JCC,
   RDX WL:PRIMITIVES IMM32,
   entry CALL,
   RDX BOOT:GLOBAL-WL-CELL CELL@,
   done X64CODE:LBL,
   RECORD-CLOSE,  RET, ;

\ Jumps to `miss` unless record rcx's name is r9 + 1 + rsi bytes long, rsi
\ when r9 is 0. Clobbers rax and r10.
: NAME-LEN-SAME, ( label -- ) {: miss:label :}
   X64CODE:LBL {: whole:label :}
   RCX RAX R10 NAME-LEN,
   RAX RSI ASM-SINK ENC-SUB-RR  RAX R9 ASM-SINK ENC-SUB-RR
   R9 R9 ASM-SINK ENC-TEST-RR  C-E whole JCC,
   RAX ASM-SINK ENC-DEC
   whole X64CODE:LBL,
   RAX RAX ASM-SINK ENC-TEST-RR  C-NE miss JCC, ;

\ The name at r11 against r8's first r9 bytes, `:`, then rdi/rsi (rdi/rsi alone
\ when r9 is 0); its length is already checked. Clobbers rax, rcx, r10 and r11.
: SAME-PAIR, ( label -- ) {: miss:label :}
   X64CODE:LBL {: second:label :}
   R8 R11 R9 RCX RAX R10 miss SAME-NAME,
   R9 R9 ASM-SINK ENC-TEST-RR  C-E second JCC,
   RAX R11 R9 1 0 MEM-IDX ASM-SINK ENC-MOVZX-8-RM
   RAX $3A >IMM8 ASM-SINK ENC-CMP-RI8  C-NE miss JCC,
   R11 R11 R9 1 1 MEM-IDX ASM-SINK ENC-LEA
   second X64CODE:LBL,
   RDI R11 RSI RCX RAX R10 miss SAME-NAME, ;

\ Record rcx against the name sought (r8/r9, rdi/rsi as SAME-PAIR, reads
\ them): a match falls through, a mismatch jumps to `miss`, rcx kept either
\ way. Clobbers rax, r10 and r11.
: SAME-ROW, ( label -- ) {: miss:label :}
   X64CODE:LBL X64CODE:LBL {: bad:label hit:label :}
   miss NAME-LEN-SAME,
   RCX R11 RAX NAME-AT,
   RCX ASM-SINK ENC-PUSH
   bad SAME-PAIR,
   RCX ASM-SINK ENC-POP  hit JMP,
   bad X64CODE:LBL,
   RCX ASM-SINK ENC-POP  miss JMP,
   hit X64CODE:LBL, ;

\ r10 is the folded name's hash; rdx is the wordlist. The same recording
\ contract as WLFIND:OBSERVE,; the native buffer grows by calling its owner.
: OBSERVE, ( -- )
   X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL {: again:label main:label room:label done:label :}
   again X64CODE:LBL,
   RAX DATA-REG SRCLOC:READS-CELL MEM-OFF ASM-SINK ENC-MOV-RM
   RAX RAX ASM-SINK ENC-TEST-RR  C-E done JCC,
   RCX RAX 0 MEM-OFF ASM-SINK ENC-MOV-RM
   RCX 1 >IMM8 ASM-SINK ENC-CMP-RI8  C-NE done JCC,
   R11 DATA-REG TASK-TCB-CELL MEM-OFF ASM-SINK ENC-MOV-RM
   R11 R11 ASM-SINK ENC-TEST-RR  C-E main JCC,
      RCX RAX ASM-SINK ENC-MOV-RR
      RAX 1 IMM32,  R11 2 IMM32,
      R11 RCX MEM-AT ASM-SINK ENC-LOCK-CMPXCHG-MR
      done JMP,
   main X64CODE:LBL,
   RCX RAX SRCLOC:READS-PROBE-SUSPENDED MEM-OFF ASM-SINK ENC-MOV-RM
   RCX RCX ASM-SINK ENC-TEST-RR  C-NE done JCC,
   RCX RAX SRCLOC:READS-PROBE-N MEM-OFF ASM-SINK ENC-MOV-RM
   R11 RAX SRCLOC:READS-PROBE-CAP MEM-OFF ASM-SINK ENC-MOV-RM
   RCX R11 ASM-SINK ENC-CMP-RR  C-B room JCC,
      RDI ASM-SINK ENC-PUSH  RSI ASM-SINK ENC-PUSH
      RDX ASM-SINK ENC-PUSH  R8 ASM-SINK ENC-PUSH
      R9 ASM-SINK ENC-PUSH   R10 ASM-SINK ENC-PUSH
      RAX RAX SRCLOC:READS-PROBE-XT MEM-OFF ASM-SINK ENC-MOV-RM
      RAX ASM-SINK ENC-CALL-REG
      R10 ASM-SINK ENC-POP   R9 ASM-SINK ENC-POP
      R8 ASM-SINK ENC-POP    RDX ASM-SINK ENC-POP
      RSI ASM-SINK ENC-POP   RDI ASM-SINK ENC-POP
      again JMP,
   room X64CODE:LBL,
      R11 RAX SRCLOC:READS-PROBE-MAP MEM-OFF ASM-SINK ENC-MOV-RM
      R10 R11 RCX 1 0 MEM-IDX ASM-SINK ENC-MOV-MR
      RDX R11 RCX 1 8 MEM-IDX ASM-SINK ENC-MOV-MR
      RCX 16 >IMM8 ASM-SINK ENC-ADD-RI8
      RCX RAX SRCLOC:READS-PROBE-N MEM-OFF ASM-SINK ENC-MOV-MR
   done X64CODE:LBL, ;

\ The hash probe, rax the table: the first live row in the name's chain; an
\ empty slot, which every chain has, answers absent.
: HASH-PROBE, ( -- )
   X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL
   {: probe:label miss:label next:label absent:label :}
   R10 RDX RAX R11 SLOT,                               \ r10 = the slot
   probe X64CODE:LBL,
   RCX R10 SLOT@,
   RCX RCX ASM-SINK ENC-TEST-RR  C-E absent JCC,       \ an empty slot
   RCX ASM-SINK ENC-DEC
   RCX NDICT-REG ASM-SINK ENC-CMP-RR  C-GE next JCC,   \ a stale, rolled back one
   RCX ROW,
   RDX RCX REC-WID MEM-OFF ASM-SINK ENC-CMP-RM  C-NE next JCC,
   R10 ASM-SINK ENC-PUSH  R11 ASM-SINK ENC-PUSH        \ SAME-ROW, clobbers them
   miss SAME-ROW,
   RSP 16 >IMM8 ASM-SINK ENC-ADD-RI8
   RAX RCX ASM-SINK ENC-MOV-RR
   RECORD-CLOSE,  RET,
   miss X64CODE:LBL,
   R11 ASM-SINK ENC-POP  R10 ASM-SINK ENC-POP
   next X64CODE:LBL,
   R10 R11 NEXT-SLOT,
   probe JMP,
   absent X64CODE:LBL,
   RAX ZERO-REG,
   FIND-PAIR-LBL RETRY, ;

\ The scan: the last matching row, kept at [rsp] while rcx walks the records.
\ FIND-HELPER, branches to FIND-SCAN-LBL inside its frame record; the retry calls
\ `entry`, which opens one. FIND-SCAN-LBL lies in the record (SCAN) `entry`
\ starts, never at a record's start.
: SCAN, ( label -- ) {: entry:label :}
   X64CODE:LBL X64CODE:LBL X64CODE:LBL {: row:label skip:label done:label :}
   X64CODE:LBL {: end:label :}
   s" (SCAN)" entry LABEL>N end LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   entry X64CODE:LBL,  RECORD-OPEN,
   FIND-SCAN-LBL X64CODE:LBL,
   RAX ZERO-REG,  RAX ASM-SINK ENC-PUSH
   RCX DBASE@,
   row X64CODE:LBL,
   RAX NDICT-REG DREC >IMM8 ASM-SINK ENC-IMUL-RRI8
   RAX DBASE-AT ASM-SINK ENC-ADD-RM
   RCX RAX ASM-SINK ENC-CMP-RR  C-AE done JCC,         \ past the last record
   RDX RCX REC-WID MEM-OFF ASM-SINK ENC-CMP-RM  C-NE skip JCC,
   skip SAME-ROW,
   RCX RSP 0 MEM-OFF ASM-SINK ENC-MOV-MR
   skip X64CODE:LBL,
   RCX DREC >IMM8 ASM-SINK ENC-ADD-RI8
   row JMP,
   done X64CODE:LBL,
   RAX ASM-SINK ENC-POP
   entry RETRY,
   end X64CODE:LBL, ;

\ WLFIND:LENTRY's twin, by its rules: in rdi = name, rsi = length, rdx = wid;
\ out rax = the record, code cell first, or 0. FIND-PAIR-LBL is
\ WLFIND:LPAIR's twin: the name `first:second` without composing it, r8 =
\ first, r9 = its length (not 0), rdi/rsi = second. Both keep rdi, rsi, rdx
\ and r8, and clobber rcx, r10 and r11; FIND-LBL zeroes r9, the pair keeps it.
\ Each opens its frame record first; FIND-LBL then joins the pair's search.
\ The probe and the scan push, inside that record.
: FIND-HELPER, ( -- )
   X64CODE:LBL X64CODE:LBL {: search:label scan:label :}
   s" (FIND)" FIND-LBL LABEL>N FIND-PAIR-LBL LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   s" (FIND-PAIR)" FIND-PAIR-LBL LABEL>N scan LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   FIND-LBL X64CODE:LBL,  RECORD-OPEN,
   R9 ZERO-REG,  search JMP,
   FIND-PAIR-LBL X64CODE:LBL,  RECORD-OPEN,
   search X64CODE:LBL,
   R8 R9 RDI RSI R10 RCX RAX R11 HASH-PAIR,
   OBSERVE,
   RDX WL:RETIRED >IMM8 ASM-SINK ENC-CMP-RI8  C-E FIND-SCAN-LBL JCC,
   RAX DATA-REG HIDXP-CELL MEM-OFF ASM-SINK ENC-MOV-RM
   RAX RAX ASM-SINK ENC-TEST-RR  C-E FIND-SCAN-LBL JCC,
   HASH-PROBE,  scan SCAN, ;

\ LHEADREC's twin ( rdi = head, rsi = its length ): rax = the namespace row
\ the head names, or 0. Inside package A, or a part of it, that is A's part
\ `A:head` first, then a top-level package. It keeps rdi and rsi and clobbers
\ rcx, rdx and r8-r11. Its frame record closes before the tail jump.
: HEAD-ROW-HELPER, ( -- )
   X64CODE:LBL X64CODE:LBL X64CODE:LBL {: top:label bare:label done:label :}
   X64CODE:LBL {: end:label :}
   s" (HEAD-ROW)" HEAD-ROW-LBL LABEL>N end LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   HEAD-ROW-LBL X64CODE:LBL,  RECORD-OPEN,
   RDX BOOT:NAMESPACE-WL-CELL CELL@,
   RAX DATA-REG ENCLOSING:REC MEM-OFF ASM-SINK ENC-MOV-RM
   RAX RAX ASM-SINK ENC-TEST-RR  C-NE top JCC,
   RAX DATA-REG PKG-REC-CELL MEM-OFF ASM-SINK ENC-MOV-RM
   RAX RAX ASM-SINK ENC-TEST-RR  C-E bare JCC,
   top X64CODE:LBL,
   RAX R9 RCX NAME-LEN,                                \ r9 = A's name length
   RAX R8 RCX NAME-AT,                                 \ r8 = A's name bytes
   FIND-PAIR-LBL CALL,
   RAX RAX ASM-SINK ENC-TEST-RR  C-NE done JCC,
   bare X64CODE:LBL,  RECORD-CLOSE,
   FIND-LBL JMP,                                       \ its ret is this one's
   done X64CODE:LBL,
   RECORD-CLOSE,  RET,
   end X64CODE:LBL, ;

\ r8 = the first slot of record rdi's chain, r9 = the slot count less 1. It keeps
\ rdi and clobbers rax rcx rdx rsi r10 r11.
: CHAIN, ( -- )
   RAX RDI ASM-SINK ENC-MOV-RR  RAX ROW,
   RCX RAX REC-WID MEM-OFF ASM-SINK ENC-MOV-RM
   RAX RDX R8 NAME-LEN,
   RAX RSI R8 NAME-AT,
   RSI RDX R8 R9 R10 R11 HASH,
   RAX DATA-REG HIDXP-CELL MEM-OFF ASM-SINK ENC-MOV-RM
   R8 RCX R10 R9 SLOT, ;

\ Index record rdi at the first empty or stale slot of its chain; meeting rdi
\ before either writes nothing. Keeps rdi, r9 = the slot count less 1, clobbers
\ rax rcx rdx rsi r8 r10 r11.
: INSERT, ( -- )
   X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL
   {: probe:label empty:label put:label done:label :}
   CHAIN,
   probe X64CODE:LBL,
   R10 R8 SLOT@,
   R10 R10 ASM-SINK ENC-TEST-RR  C-E empty JCC,
   R10 ASM-SINK ENC-DEC
   R10 RDI ASM-SINK ENC-CMP-RR  C-E done JCC,
   R10 NDICT-REG ASM-SINK ENC-CMP-RR  C-GE put JCC,    \ stale: reuse its claim
   R8 R9 NEXT-SLOT,
   probe JMP,
   empty X64CODE:LBL,
   R10 DATA-REG HIDX:CLAIMS MEM-OFF ASM-SINK ENC-MOV-RM
   R10 ASM-SINK ENC-INC
   R10 DATA-REG HIDX:CLAIMS MEM-OFF ASM-SINK ENC-MOV-MR
   put X64CODE:LBL,
   R10 RDI 1 MEM-OFF ASM-SINK ENC-LEA
   R10 R64>N >R32 RAX R8 4 CELL MEM-IDX ASM-SINK ENC-MOV32-MR
   done X64CODE:LBL, ;

\ Branch to `held` when rdi's chain holds rdi before its first empty slot, as a
\ probe walks it; else fall through. Keeps rdi, clobbers rax rcx rdx rsi r8-r11.
: HELD, ( label -- ) {: held:label :}
   X64CODE:LBL X64CODE:LBL {: probe:label none:label :}
   CHAIN,
   probe X64CODE:LBL,
   R10 R8 SLOT@,
   R10 R10 ASM-SINK ENC-TEST-RR  C-E none JCC,
   R10 ASM-SINK ENC-DEC
   R10 RDI ASM-SINK ENC-CMP-RR  C-E held JCC,
   R8 R9 NEXT-SLOT,
   probe JMP,
   none X64CODE:LBL, ;

HB-TARGET-LINUX? [if]
-12 constant -ENOMEM
4 constant DONTNEED    \ include/uapi/asm-generic/mman-common.h

\ rax = a failed call's answer: goes to the label unless it is ENOMEM.
: ENOMEM-ONLY, ( label -- ) {: failed:label :}
   RAX -ENOMEM >IMM8 ASM-SINK ENC-CMP-RI8  C-NE failed JCC, ;

\ Gives back the pages of the rsi bytes at rdi: rax 0, carry when Linux refuses
\ (locked pages). madvise is syscall 28. Clobbers rcx, rdx and r11.
: PAGES-DROP, ( -- )  RDX DONTNEED IMM32,  28 SYS, ;

\ Releases the rsi bytes mapped at rdi: rax 0, carry when refused. A process at
\ its mapping limit (vm.max_map_count) is refused, with ENOMEM, a munmap that
\ would split a mapping, and anonymous mappings beside each other are one: the
\ span's pages go back instead. Clobbers rcx and r11, as a system call does.
: SPAN-RELEASE, ( -- )
   X64CODE:LBL X64CODE:LBL {: failed:label done:label :}
   UNMAP,  C-AE done JCC,
   failed ENOMEM-ONLY,
   RDX ASM-SINK ENC-PUSH  PAGES-DROP,  RDX ASM-SINK ENC-POP
   failed X64CODE:LBL,  SYS-CARRY,
   done X64CODE:LBL, ;

\ rax = the refusal to resize the rsi bytes at rdi to rdx: a shrink refused as
\ SPAN-RELEASE,'s munmap is gives back the pages past the new size and goes to
\ done with rdi's address and 0, any other refusal to failed. Clobbers r8.
: SHRINK-REFUSED, ( label label -- ) {: failed:label done:label :}
   failed ENOMEM-ONLY,
   RDX RSI ASM-SINK ENC-CMP-RR  C-AE failed JCC,
   RDX 4095 >IMM32 ASM-SINK ENC-ADD-RI32  RDX -4096 >IMM32 ASM-SINK ENC-AND-RI32
   R8 RDI ASM-SINK ENC-MOV-RR
   RDI RDX ASM-SINK ENC-ADD-RR  RSI RDX ASM-SINK ENC-SUB-RR
   PAGES-DROP,
   RDI R8 ASM-SINK ENC-MOV-RR  C-B failed JCC,
   RAX RDI ASM-SINK ENC-MOV-RR  RCX ZERO-REG,  done JMP, ;
[then]

HB-TARGET-LINUX? 0= [if]
\ Releases the rsi bytes mapped at rdi: rax 0, carry when refused.
: SPAN-RELEASE, ( -- ) UNMAP, ;

: SHRINK-REFUSED, ( label label -- ) 2drop ;
[then]

\ size = the bytes of a table whose slot count less 1 is mask.
: TABLE-BYTES, ( r64 r64 -- ) {: size:r64 mask:r64 :}
   size mask ASM-SINK ENC-MOV-RR
   size 2 >IMM8 ASM-SINK ENC-SHL-RI8  size 12 >IMM8 ASM-SINK ENC-ADD-RI8 ;

\ EMIT-HIDX's twin, whose comment says what the three do: ADD-LBL indexes record
\ r14 - 1, REKEY-LBL record rdi, and BUILD-LBL makes the table and indexes
\ [0, r14). The cell under each frame record holds the record after the last one
\ to index.
: INDEX-HELPER, ( -- )
   X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL
   {: fill:label done:label build:label move:label fresh:label ready:label fail:label end:label :}
   s" (ADD)" ADD-LBL LABEL>N REKEY-LBL LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   s" (REKEY)" REKEY-LBL LABEL>N BUILD-LBL LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   s" (BUILD)" BUILD-LBL LABEL>N end LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   ADD-LBL X64CODE:LBL,  RECORD-OPEN,
   RAX DATA-REG HIDXP-CELL MEM-OFF ASM-SINK ENC-MOV-RM
   RAX RAX ASM-SINK ENC-TEST-RR  C-E done JCC,
   RDI NDICT-REG -1 MEM-OFF ASM-SINK ENC-LEA
   NDICT-REG ASM-SINK ENC-PUSH
   fill X64CODE:LBL,                                   \ index records [rdi, [rsp])
   INSERT,
   RDI ASM-SINK ENC-INC
   RDI RSP MEM-AT ASM-SINK ENC-CMP-RM  C-L fill JCC,
   RAX R9 ASM-SINK ENC-MOV-RR  RAX 2 >IMM8 ASM-SINK ENC-SHR-RI8
   R9 RAX ASM-SINK ENC-SUB-RR                          \ r9 = 3/4 of the slots
   R9 DATA-REG HIDX:CLAIMS MEM-OFF ASM-SINK ENC-CMP-RM  C-LE build JCC,
   done X64CODE:LBL,
   ASM-SINK ENC-LEAVE  RET,
   REKEY-LBL X64CODE:LBL,  RECORD-OPEN,
   RAX DATA-REG HIDXP-CELL MEM-OFF ASM-SINK ENC-MOV-RM
   RAX RAX ASM-SINK ENC-TEST-RR  C-E done JCC,
   done HELD,
   RAX RDI 1 MEM-OFF ASM-SINK ENC-LEA  RAX ASM-SINK ENC-PUSH
   fill JMP,
   BUILD-LBL X64CODE:LBL,  RECORD-OPEN,
   NDICT-REG ASM-SINK ENC-PUSH
   build X64CODE:LBL,
   RDX NDICT-REG ASM-SINK ENC-MOV-RR
   RDX 2 >IMM8 ASM-SINK ENC-SHL-RI8  RDX ASM-SINK ENC-DEC
   RDX $3FFFF >IMM32 ASM-SINK ENC-OR-RI32
   RCX RDX ASM-SINK ENC-BSR  RCX ASM-SINK ENC-NOT
   RDX -1 >IMM32 ASM-SINK ENC-MOV-RI32
   RDX ASM-SINK ENC-SHR-CL                             \ rdx = the slot count less 1
   RDI DATA-REG HIDXP-CELL MEM-OFF ASM-SINK ENC-MOV-RM
   RDI RDI ASM-SINK ENC-TEST-RR  C-E fresh JCC,
   RCX RDI MEM-AT ASM-SINK ENC-MOV-RM
   RSI RCX TABLE-BYTES,
   RCX RDX ASM-SINK ENC-CMP-RR  C-NE move JCC,
   RDI CELL >IMM8 ASM-SINK ENC-ADD-RI8
   RCX RSI CELL negate MEM-OFF ASM-SINK ENC-LEA
   RAX ZERO-REG,  ASM-SINK ENC-REP-STOSB
   ready JMP,
   move X64CODE:LBL,
   SPAN-RELEASE,                                       \ keeps rdx
   fresh X64CODE:LBL,
   RDX ASM-SINK ENC-PUSH
   RSI RDX TABLE-BYTES,
   MAP-ANON,  C-B fail JCC,
   RDX ASM-SINK ENC-POP
   RDX RAX MEM-AT ASM-SINK ENC-MOV-MR
   RAX DATA-REG HIDXP-CELL MEM-OFF ASM-SINK ENC-MOV-MR
   ready X64CODE:LBL,
   RDI ZERO-REG,
   RDI DATA-REG HIDX:CLAIMS MEM-OFF ASM-SINK ENC-MOV-MR
   NDICT-REG RSP MEM-AT ASM-SINK ENC-MOV-MR
   fill JMP,
   fail X64CODE:LBL,
   s" hb: mapping the dictionary index failed; raise the address-space limit (ulimit -v) above its size in bytes:"
   EXIT-STATUS:SYSTEM RSI X64CRASH:DIE-LINE-VALUE-LEAVE,
   end X64CODE:LBL,  X64CODE:DATA-AFTER, ;

: INDEX-HELPERS, ( -- )
   X64CODE:LBL FIND-CELL !  X64CODE:LBL FIND-PAIR-CELL !
   X64CODE:LBL FIND-SCAN-CELL !
   X64CODE:LBL BUILD-CELL !  X64CODE:LBL ADD-CELL !  X64CODE:LBL REKEY-CELL !
   X64CODE:LBL HEAD-ROW-CELL !
   FIND-HELPER,  HEAD-ROW-HELPER,  INDEX-HELPER, ;

public

\ The index's call sites, the twins of habu1.f's LHIDXBUILD and LHIDXADD calls:
\ build the table over [0, r14) and index the record just published. Each keeps
\ every VM register and clobbers rax rcx rdx rsi rdi and r8-r11; a rejected
\ mapping exits 71 and says its size.
: HIDX-BUILD, ( -- ) BUILD-LBL CALL, ;
: HIDX-ADD, ( -- ) ADD-LBL CALL, ;

private

: DSP ( -- r64 ) ENGINE-GPR:X64-DSTACK >R64 ;
: INDEX-REG ( -- r64 ) ENGINE-GPR:X64-INDEX >R64 ;
: FRAME-REG ( -- r64 ) ENGINE-GPR:X64-FRAME >R64 ;
: POP, ( r64 -- ) R64>N G-POP ;
: PUSH, ( r64 -- ) R64>N G-PUSH ;
: DROP, ( -- ) DSP CELL >IMM8 ASM-SINK ENC-SUB-RI8 ;

: PEEK, ( r64 n -- ) {: r:r64 depth:n :}
   r DSP depth 1+ CELL * negate MEM-OFF ASM-SINK ENC-MOV-RM ;

\ Fresh anonymous storage: ( bytes -- ptr ior ), a null pointer and -1 for a
\ length that is not positive or a mapping that fails.
: MAP-ANON-ROW ( -- )
   X64CODE:LBL X64CODE:LBL {: failed:label done:label :}
   RSI POP,
   RSI RSI ASM-SINK ENC-TEST-RR  C-LE failed JCC,
   MAP-ANON,  C-B failed JCC,
   RCX ZERO-REG,  done JMP,
   failed X64CODE:LBL,
   RAX ZERO-REG,  RCX -1 >IMM32 ASM-SINK ENC-MOV-RI32
   done X64CODE:LBL,
   0 G-PUSH  1 G-PUSH ;

\ ( addr len -- 0|-1 ).
: MUNMAP-ROW ( -- )  RSI POP, RDI POP,  SPAN-RELEASE,  SYS-PUSH ;

\ ( addr old-bytes new-bytes -- addr' ior ): addr and -1, the mapping as it
\ was, for a new length that is not positive or a remapping that fails.
: MREMAP-ROW ( -- )
   X64CODE:LBL X64CODE:LBL X64CODE:LBL {: refused:label failed:label done:label :}
   RDX POP,  RSI POP,  RDI POP,
   RDX RDX ASM-SINK ENC-TEST-RR  C-LE failed JCC,
   REMAP,  C-B refused JCC,
   RCX ZERO-REG,  done JMP,
   refused X64CODE:LBL,  failed done SHRINK-REFUSED,
   failed X64CODE:LBL,
   RAX RDI ASM-SINK ENC-MOV-RR  RCX -1 >IMM32 ASM-SINK ENC-MOV-RI32
   done X64CODE:LBL,
   0 G-PUSH  1 G-PUSH ;

\ RAX receives the named import's address from this run's GOT; it enters as the
\ text address RBASE-CELL holds. The image's header names the read-write
\ tail's address.
: GOT-ENTRY, ( str -- )
   ELF:IMPORT-SLOT ELF:SLOT-OFF {: slot:n :}
   RAX FIXED-LAYOUT:CODE-OFF >IMM32 ASM-SINK ENC-SUB-RI32
   RAX RAX FIXED-LAYOUT:IMAGE-TAIL-VA-OFF MEM-OFF ASM-SINK ENC-MOV-RM
   RAX RAX slot MEM-OFF ASM-SINK ENC-MOV-RM ;

: LIBC-ENTRY, ( str -- )
   RAX DATA-REG RBASE-CELL MEM-OFF ASM-SINK ENC-MOV-RM  GOT-ENTRY, ;

public

\ Call the C function at r11 under the SysV ABI: the register arguments already
\ in rdi rsi rdx rcx r8 r9 and xmm0..7, and the r10 cells at rax (a count >= 0)
\ as its stack arguments; the answer is in rax/rdx or xmm0. al is set to n, the
\ bound on vector arguments a variadic callee reads to decide whether it saves
\ xmm0..7. The loop index is pushed and r12 holds the rsp under it, so a fault
\ in the copy throws with the data stack pointer in its register. The other VM
\ registers survive by the callee-saved rule; rax rcx rdx rsi rdi, r8-r11 and
\ the XMM registers do not. No private cell occupies the published Habu data
\ stack while C calls back.
: SYSV-CALL, ( n -- ) {: vecs:n :}
   X64CODE:LBL X64CODE:LBL {: copy:label called:label :}
   INDEX-REG ASM-SINK ENC-PUSH
   INDEX-REG RSP ASM-SINK ENC-MOV-RR
   R11 ASM-SINK ENC-PUSH
   R11 R10 ASM-SINK ENC-MOV-RR  R11 3 >IMM8 ASM-SINK ENC-SHL-RI8
   RSP R11 ASM-SINK ENC-SUB-RR
   RSP -16 >IMM8 ASM-SINK ENC-AND-RI8
   R10 R10 ASM-SINK ENC-TEST-RR  C-E called JCC,
   copy X64CODE:LBL,
   R10 ASM-SINK ENC-DEC
   R11 RAX R10 CELL 0 MEM-IDX ASM-SINK ENC-MOV-RM
   R11 RSP R10 CELL 0 MEM-IDX ASM-SINK ENC-MOV-MR
   C-NE copy JCC,
   called X64CODE:LBL,
   R11 INDEX-REG CELL negate MEM-OFF ASM-SINK ENC-MOV-RM  \ the function, under the saved r12
   RAX vecs IMM32,
   R11 FOREIGN-CALL,
   RSP INDEX-REG ASM-SINK ENC-MOV-RR
   INDEX-REG ASM-SINK ENC-POP ;

\ Call the C function at rax with its integer register arguments only:
\ SYSV-CALL,'s zero-cell case, with no vector arguments.
: C-CALL, ( -- )
   R11 RAX ASM-SINK ENC-MOV-RR  R10 ZERO-REG,  0 SYSV-CALL, ;

\ The catch frame, STACK-ABI:CATCH-BYTES on the machine stack and chained
\ through HND-CELL, laid out as habu1.f BCATCH lays it. The shared ABI names
\ its saved pending definition, stack extent, output-device cells and loop
\ index register; the remaining byte offsets are below.
0 constant CATCH-PREV       \ the handler this one hides
8 constant CATCH-DSP        \ the data stack pointer once the xt is popped
16 constant CATCH-MSP       \ rsp at CAUGHT,'s entry, above the frame
24 constant CATCH-RESUME    \ where a throw resumes, the code in rax
32 constant CATCH-RET       \ the cell at CATCH-MSP
40 constant CATCH-RDEPTH    \ RSP-CELL, the return stack's depth
48 constant CATCH-LTOP      \ LOOPSP-CELL, the loop stack's top

\ An xt is a code address a body enters by `call`; the code it runs owns every
\ scratch register, so what a body needs after the call waits on the machine stack.

private

: MOV-LOAD, ( r64 r64 n -- ) {: r:r64 base:r64 off:n :}
   r base off MEM-OFF ASM-SINK ENC-MOV-RM ;
: MOV-STORE, ( r64 r64 n -- ) {: r:r64 base:r64 off:n :}
   r base off MEM-OFF ASM-SINK ENC-MOV-MR ;

\ An ordered xt at or above this thread's CP can name code
\ published after the thread started.
: CALLABLE, ( -- )
   X64CODE:LBL {: old:label :}
   RAX CP-REG ASM-SINK ENC-CMP-RR  C-B old JCC,
   ASM-SINK ENC-CODE-SYNC
   old X64CODE:LBL, ;

\ Bit 63 marks a stack record: rdi receives its address and rax its code.
\ Invocation setup preserves rdi until the quotation saves it in its frame.
: QUOTATION-RECORD, ( -- )
   X64CODE:LBL {: plain:label :}
   RAX RAX ASM-SINK ENC-TEST-RR C-NS plain JCC,
   RDI $7FFFFFFFFFFFFFFF IMM64,
   RDI RAX ASM-SINK ENC-AND-RR
   RAX RDI 0 MOV-LOAD,
   plain X64CODE:LBL, ;

\ Call the passed execution token in rax; n is the bytes the body keeps on the
\ machine stack below its frame record.
: INVOKE, ( n -- ) {: depth:n :}
   QUOTATION-RECORD,  CALLABLE,
   depth CELL + EXEC-CALL, ;

\ Exit with rdi when it is a status in [n, 255], and with EXIT-STATUS:UNCAUGHT otherwise:
\ the kernel would keep only the low byte, so a negative code could exit 0.
\ The tails of habu1.f BDIE (n = 0) and BTHROW (n = 1).
: RC-EXIT, ( n -- ) {: lo:n :}
   X64CODE:LBL {: wide:label :}
   RAX RDI lo negate MEM-OFF ASM-SINK ENC-LEA
   RAX 255 lo - >IMM32 ASM-SINK ENC-CMP-RI32  C-A wide JCC,
   OS-EXIT,
   wide X64CODE:LBL,
   EXIT-STATUS:UNCAUGHT EXIT-GROUP, ;

\ execute-floor takes an interpreter-owned code address, never a local record.
\ Call it from inside its frame record, then answer whether it left the
\ data stack below the base in S0-CELL. Below, the stack is reset to the base
\ before the flag is pushed, so the push lands at the base and not on the low
\ guard page.
: EXECUTE-FLOOR, ( -- )
   X64CODE:LBL {: above:label :}
   RAX POP,  CALLABLE,  CELL EXEC-CALL,
   RCX ZERO-REG,
   RAX DATA-REG S0-CELL MOV-LOAD,
   DSP RAX ASM-SINK ENC-CMP-RR  C-AE above JCC,
   DSP RAX ASM-SINK ENC-MOV-RR
   RCX -1 >IMM32 ASM-SINK ENC-MOV-RI32
   above X64CODE:LBL,
   RCX PUSH, ;

\ The return stack is RSP-CELL cells deep from the base in
\ STACK-ABI:RETURN-BASE-CELL, as habu1.f RSTK-PUSH and RSTK-POP address it; a
\ push past RETURN-CELLS lands on its guard page. RSTACK, loads the depth into
\ rcx and the base into rsi, and RSLOT is the cell n cells past the depth.
: RSTACK, ( -- )
   RCX DATA-REG RSP-CELL MOV-LOAD,
   RSI DATA-REG STACK-ABI:RETURN-BASE-CELL MOV-LOAD, ;
: RSLOT ( n -- mem ) {: k:n :} RSI RCX CELL k CELL * MEM-IDX ;

: 2>R, ( -- )
   RDX POP,  RAX POP,  RSTACK,
   RAX 0 RSLOT ASM-SINK ENC-MOV-MR  RDX 1 RSLOT ASM-SINK ENC-MOV-MR
   RCX 2 >IMM8 ASM-SINK ENC-ADD-RI8  RCX DATA-REG RSP-CELL MOV-STORE, ;

: 2R>, ( -- )
   RSTACK,
   RCX 2 >IMM8 ASM-SINK ENC-SUB-RI8  RCX DATA-REG RSP-CELL MOV-STORE,
   RAX 0 RSLOT ASM-SINK ENC-MOV-RM  RDX 1 RSLOT ASM-SINK ENC-MOV-RM
   RAX PUSH,  RDX PUSH, ;

: 2R@, ( -- )
   RSTACK,
   RAX -2 RSLOT ASM-SINK ENC-MOV-RM  RDX -1 RSLOT ASM-SINK ENC-MOV-RM
   RAX PUSH,  RDX PUSH, ;

\ Completed or abandoned definitions leave no local or token-mark state.
: CLEAR-LOCALS, ( -- )
   RAX ZERO-REG,
   RAX LOCN-CELL CELL!,  RAX CAPDEPTH-CELL CELL!,  RAX RAWNEXT-CELL CELL!,
   RAX TOKLOCN-CELL CELL!,  RAX TOKDEPTH-CELL CELL!,  RAX TOKRAW-CELL CELL!, ;

\ A caught compiler failure leaves its handler, return and loop state to the catch
\ frame; definition-local state is abandoned before the frame's recovery retires its records.
: DEF-ABORT-BODY ( -- )
   RAX ZERO-REG,
   RAX NCOMP-DISPATCH:COMP-LATCH-CELL CELL!,
   RAX VSP-CELL CELL!,
   RAX BODYLEN-CELL CELL!,  RAX EXITH-CELL CELL!,
   RAX PEND-CELL CELL!,  RAX CMM-CELL CELL!,
   RAX TSIG-A-CELL CELL!,  RAX TSIG-U-CELL CELL!,
   RAX TCSIG-A-CELL CELL!,  RAX TCSIG-U-CELL CELL!,
   RAX CRSIG-A-CELL CELL!,  RAX CRSIG-U-CELL CELL!,
   RAX DOESB-CELL CELL!,  RAX TRUSTED-CELL CELL!,  RAX CLAUSE-CELL CELL!,
   CLEAR-LOCALS, ;

\ Pop an xt and call it under a catch frame: the twin of habu1.f BCATCH-RUN.
\ The frame saves the caller's whole execution state, links in as the handler
\ and is unlinked on the return, which leaves 0 in rax; a throw restores the
\ state, unlinks the frame and resumes at the label this answers, with its code
\ in rax. The caller places that label after the return path; n is the bytes
\ it keeps on the machine stack above the frame and below its frame record,
\ whose rbp the frame keeps.
: CATCH-RUN, ( n -- label ) {: above:n :}
   X64CODE:LBL {: resume:label :}
   RAX POP, QUOTATION-RECORD,
   RSP STACK-ABI:CATCH-BYTES >IMM32 ASM-SINK ENC-SUB-RI32
   RCX DATA-REG HND-CELL MOV-LOAD,  RCX RSP CATCH-PREV MOV-STORE,
   DSP RSP CATCH-DSP MOV-STORE,
   RCX RSP STACK-ABI:CATCH-BYTES MEM-OFF ASM-SINK ENC-LEA
   RCX RSP CATCH-MSP MOV-STORE,
   RDX RCX 0 MOV-LOAD,  RDX RSP CATCH-RET MOV-STORE,
   RCX resume MOVABS,  RCX RSP CATCH-RESUME MOV-STORE,
   RCX DATA-REG RSP-CELL MOV-LOAD,  RCX RSP CATCH-RDEPTH MOV-STORE,
   RCX DATA-REG LOOPSP-CELL MOV-LOAD,  RCX RSP CATCH-LTOP MOV-STORE,
   RCX DATA-REG PEND-CELL MOV-LOAD,  RCX RSP STACK-ABI:CATCH-PEND MOV-STORE,
   RCX DATA-REG STACK-ABI:BASE-CELL MOV-LOAD,
   RCX RSP STACK-ABI:CATCH-BASE MOV-STORE,
   RCX DATA-REG STACK-ABI:CAP-CELL MOV-LOAD,
   RCX RSP STACK-ABI:CATCH-CAP MOV-STORE,
   RCX DATA-REG GENIO-ABI:BUSY-CELL MOV-LOAD,
   RCX RSP STACK-ABI:CATCH-BUSY MOV-STORE,
   RCX DATA-REG GENIO-ABI:ACTIVE-CELL MOV-LOAD,
   RCX RSP STACK-ABI:CATCH-ACTIVE MOV-STORE,
   INDEX-REG RSP STACK-ABI:CATCH-IDX MOV-STORE,
   FRAME-REG RSP STACK-ABI:CATCH-FP MOV-STORE,
   RSP DATA-REG HND-CELL MOV-STORE,
   CALLABLE,  above STACK-ABI:CATCH-BYTES + CELL + EXEC-CALL,
   RCX RSP CATCH-PREV MOV-LOAD,  RCX DATA-REG HND-CELL MOV-STORE,
   RSP STACK-ABI:CATCH-BYTES >IMM32 ASM-SINK ENC-ADD-RI32
   RAX ZERO-REG,
   resume ;

\ Restore the state the frame in rdx saved, unlink it and resume where CAUGHT,
\ left, the code still in rax, rdx kept for the switch. A delivered fault ends
\ here; abandon only a definition opened since the catch began.
: RESUME, ( -- )
   X64CODE:LBL {: kept:label :}
   RCX ZERO-REG,  RCX DATA-REG FAULT-MARK-CELL MOV-STORE,
   RCX DATA-REG PEND-CELL MOV-LOAD,
   RCX RCX ASM-SINK ENC-TEST-RR  C-E kept JCC,
   R8 RDX STACK-ABI:CATCH-PEND MOV-LOAD,
   RCX R8 ASM-SINK ENC-CMP-RR  C-E kept JCC,
   R9 RAX ASM-SINK ENC-MOV-RR
   DEF-ABORT-BODY
   RAX R9 ASM-SINK ENC-MOV-RR
   kept X64CODE:LBL,
   DSP RDX CATCH-DSP MOV-LOAD,
   RCX RDX STACK-ABI:CATCH-BASE MOV-LOAD,
   RCX DATA-REG STACK-ABI:BASE-CELL MOV-STORE,
   RCX RDX STACK-ABI:CATCH-CAP MOV-LOAD,
   RCX DATA-REG STACK-ABI:CAP-CELL MOV-STORE,
   RCX RDX STACK-ABI:CATCH-BUSY MOV-LOAD,
   RCX DATA-REG GENIO-ABI:BUSY-CELL MOV-STORE,
   RCX RDX STACK-ABI:CATCH-ACTIVE MOV-LOAD,
   RCX DATA-REG GENIO-ABI:ACTIVE-CELL MOV-STORE,
   RCX RDX CATCH-RDEPTH MOV-LOAD,  RCX DATA-REG RSP-CELL MOV-STORE,
   RCX RDX CATCH-LTOP MOV-LOAD,  RCX DATA-REG LOOPSP-CELL MOV-STORE,
   INDEX-REG RDX STACK-ABI:CATCH-IDX MOV-LOAD,
   RCX RDX CATCH-PREV MOV-LOAD,  RCX DATA-REG HND-CELL MOV-STORE,
   X64BOOT:SWITCH-FP RDX STACK-ABI:CATCH-FP MOV-LOAD,
   X64BOOT:SWITCH-PC RDX CATCH-RESUME MOV-LOAD,
   X64BOOT:LSWITCH @ >LABEL JMP, ;

\ Every throw that reaches a catch ends here, the only code that moves rsp and
\ rbp to the catcher's; rdx is its catch frame. First, while PLACE-STAMP names
\ this throw and it has a chain (CHAIN-N >= 0), it appends to the chain the
\ return address of each frame record from rbp up to the catch frame, the
\ records the switch unwinds, before anything overwrites them: the twin of
\ habu1.f EMIT-THROW-SWITCH. It writes rcx, rdi, r9 and r10.
: THROW-SWITCH, ( -- )
   X64CODE:LBL X64CODE:LBL X64CODE:LBL {: walk:label stop:label done:label :}
   X64BOOT:LSWITCH @ >LABEL X64CODE:LBL,
   RCX DATA-REG PLACE-STAMP-CELL MOV-LOAD,
   RCX DATA-REG THROWS-CELL MEM-OFF ASM-SINK ENC-CMP-RM  C-NE done JCC,
   RDI DATA-REG CHAIN-N-CELL MOV-LOAD,
   RDI RDI ASM-SINK ENC-TEST-RR  C-S done JCC,
   RCX FRAME-REG ASM-SINK ENC-MOV-RR
   walk X64CODE:LBL,
   RCX RDX ASM-SINK ENC-CMP-RR  C-AE stop JCC,
   R9 RDI ASM-SINK ENC-MOV-RR
   R9 CHAIN-HALF 1 - >IMM8 ASM-SINK ENC-AND-RI8
   R9 CHAIN-HALF >IMM8 ASM-SINK ENC-OR-RI8
   RDI CHAIN-HALF >IMM8 ASM-SINK ENC-CMP-RI8  C-L R9 RDI ASM-SINK ENC-CMOVCC
   R10 RCX CELL MOV-LOAD,
   R10 DATA-REG R9 CELL CHAIN-CELL MEM-IDX ASM-SINK ENC-MOV-MR
   RDI ASM-SINK ENC-INC
   R10 RCX 0 MOV-LOAD,
   R10 RCX ASM-SINK ENC-CMP-RR  C-BE stop JCC,
   RCX R10 ASM-SINK ENC-MOV-RR  walk JMP,
   stop X64CODE:LBL,
   RDI DATA-REG CHAIN-N-CELL MOV-STORE,
   done X64CODE:LBL,
   RCX RDX CATCH-RET MOV-LOAD,
   RSP RDX CATCH-MSP MOV-LOAD,
   RCX RSP 0 MOV-STORE,
   FRAME-REG X64BOOT:SWITCH-FP ASM-SINK ENC-MOV-RR
   X64BOOT:SWITCH-PC JMP-REG,
   X64BOOT:LSWITCHED @ >LABEL X64CODE:LBL, ;

\ No handler: run the exit actions, call the reporter xt in UNCGH-CELL, when
\ one is installed, with the code on the data stack, and then exit with the
\ code, which waits on the machine stack. A throw reaches here at any depth,
\ inside the frame record its unit opened at entry, which links the chain for
\ the hooks; rsp is aligned below it for their calls.
: UNCAUGHT, ( -- )
   X64CODE:LBL {: bare:label :}
   RSP -16 >IMM8 ASM-SINK ENC-AND-RI8
   RSP 16 >IMM8 ASM-SINK ENC-SUB-RI8
   RDI RAX ASM-SINK ENC-MOV-RR  EXIT-HOOK-LBL CALL,
   RDI RSP 0 MOV-STORE,
   RCX DATA-REG UNCGH-CELL MOV-LOAD,
   RCX RCX ASM-SINK ENC-TEST-RR  C-E bare JCC,
   RDI PUSH,  RCX ASM-SINK ENC-CALL-REG
   bare X64CODE:LBL,
   RDI RSP 0 MOV-LOAD,
   1 RC-EXIT, ;

\ The default UNCGH hook consumes the code and returns. Ordinary exit codes
\ are quiet; a wider code is printed intact before UNCAUGHT, maps its status.
\ Its writes move rsp, inside the frame record it opens at entry.
: UNCAUGHT-HELPER, ( -- )
   X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL
   {: done:label number:label head:label minus:label nl:label :}
   X64CODE:LBL {: end:label :}
   X64CODE:LBL LABEL>N UNCAUGHT-ENTRY !
   s" (UNCAUGHT)" UNCAUGHT-LBL LABEL>N end LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   UNCAUGHT-LBL X64CODE:LBL,  RECORD-OPEN,
   X64ASM:RAX POP,
   X64ASM:RCX X64ASM:RAX -1 X64ASM:MEM-OFF X64CODE:ASM-SINK X64ASM:ENC-LEA
   X64ASM:RCX 254 X64ASM:>IMM32 X64CODE:ASM-SINK X64ASM:ENC-CMP-RI32  X64ASM:C-BE done X64CODE:JCC,
   X64ASM:R8 X64ASM:RAX X64CODE:ASM-SINK X64ASM:ENC-MOV-RR
   head s" hb: uncaught throw code " STR:LEN STDERR-WRITE,
   X64ASM:R8 X64ASM:R8 X64CODE:ASM-SINK X64ASM:ENC-TEST-RR  X64ASM:C-NS number X64CODE:JCC,
   minus 1 STDERR-WRITE,
   R8 ASM-SINK ENC-NEG
   number X64CODE:LBL,
   RAX R8 ASM-SINK ENC-MOV-RR  DIAG-U,
   nl 1 STDERR-WRITE,
   done X64CODE:LBL,  RECORD-CLOSE,  X64CODE:RET,
   end X64CODE:LBL,
   head s" hb: uncaught throw code " X64CODE:DATA-AFTER
   minus s" -" X64CODE:DATA-AFTER  nl s\" \n" X64CODE:DATA-AFTER
   X64CODE:DATA-AFTER, ;

\ Forward the code in rax without beginning another throw. Habu's `evaluate`
\ recovers through `catch`; the handler's frame is restored and resumed.
: RETHROW, ( -- )
   X64CODE:LBL {: none:label :}
   RDX DATA-REG HND-CELL MOV-LOAD,
   RDX RDX ASM-SINK ENC-TEST-RR  C-E none JCC,
   RESUME,
   none X64CODE:LBL,
   UNCAUGHT, ;

\ Count one throw, leaving the new count in rcx.
: COUNT-THROW, ( -- )
   RCX DATA-REG THROWS-CELL MOV-LOAD,
   RCX ASM-SINK ENC-INC
   RCX DATA-REG THROWS-CELL MOV-STORE, ;

: THROW, ( -- )  COUNT-THROW,  RETHROW, ;

\ The `throw` primitive's throw. Unless a throw on stamped this throw already,
\ it begins a chain: PLACE-STAMP := the throw's number and CHAIN-N := 0, so the
\ switch reads its frame record first, whose return address into its caller is
\ the throw's place. It writes rcx and r8.
: PLACED-THROW, ( -- )
   X64CODE:LBL {: moved:label :}
   COUNT-THROW,
   R8 DATA-REG PLACE-STAMP-CELL MOV-LOAD,
   R8 RCX ASM-SINK ENC-CMP-RR  C-E moved JCC,
   RCX DATA-REG PLACE-STAMP-CELL MOV-STORE,
   RCX ZERO-REG,  RCX DATA-REG CHAIN-N-CELL MOV-STORE,
   moved X64CODE:LBL,
   RETHROW, ;

\ The `throw` primitive's code in rax: 0 becomes -9854, E-THROW-ZERO.
: NONZERO-CODE, ( -- )
   X64CODE:LBL {: nonzero:label :}
   RAX RAX ASM-SINK ENC-TEST-RR  C-NE nonzero JCC,
   RAX -9854 IMM64,
   nonzero X64CODE:LBL, ;

\ At a throw's resume, with the code in rax: the twin of habu1.f
\ BCATCH-FORWARD. With HALT-UNWIND-CELL clear the code is delivered as always.
\ Set, a TASK:HALT is unwinding the task: while a frame remains below this one
\ (HND nonzero) this is an inner catch, which rethrows the code at once and
\ never delivers it; the task's root catch (HND 0) clears the cell and delivers
\ the code, so the runner ends the task.
: CATCH-FORWARD, ( -- )
   X64CODE:LBL X64CODE:LBL {: inner:label keep:label :}
   RCX DATA-REG HALT-UNWIND-CELL MOV-LOAD,
   RCX RCX ASM-SINK ENC-TEST-RR  C-E keep JCC,
   RCX DATA-REG HND-CELL MOV-LOAD,
   RCX RCX ASM-SINK ENC-TEST-RR  C-NE inner JCC,
   RCX DATA-REG HALT-UNWIND-CELL MOV-STORE,      \ the root: rcx = HND = 0 clears it
   keep JMP,
   inner X64CODE:LBL,  RETHROW,
   keep X64CODE:LBL, ;

\ Pop an xt and call it under a catch frame, leaving 0 in rax when it returns
\ and its throw's code when it throws: the twin of habu1.f BCATCH, which
\ forwards a halt. CAUGHT-HELD, is BCATCH-HELD's twin, which does not, for the
\ body and cleanup of finally and c2-invoke: they take the halt into their own
\ frame and resume it after their cleanup.
: CAUGHT, ( -- )
   X64CODE:LBL {: done:label :}
   0 CATCH-RUN, {: resume:label :}
   done JMP,
   resume X64CODE:LBL,  CATCH-FORWARD,
   done X64CODE:LBL, ;

: CAUGHT-HELD, ( n -- )  CATCH-RUN, X64CODE:LBL, ;

\ The record writers reject before their first store. Literal codes let a
\ host without src/lib/error.f's words build these entries. A row calls each
\ (CALL-IF,), which opens a frame record and throws.
: DPBAD-HELPER, ( -- )
   X64CODE:LBL {: end:label :}
   s" (OVERLAY-DIE)" OVERLAY-DIE-LBL LABEL>N DPBAD-LBL LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   s" (DPBAD)" DPBAD-LBL LABEL>N end LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   OVERLAY-DIE-LBL X64CODE:LBL,  RECORD-OPEN,
   RAX -9852 IMM64,  THROW,                      \ E-OVERLAY-OPEN
   DPBAD-LBL X64CODE:LBL,  RECORD-OPEN,
   RAX -9850 IMM64,  THROW,                      \ E-DATA-SPACE
   end X64CODE:LBL, ;

\ Write the span rsi, rdx to fd 1: the twin of habu2.f TERMINAL-OUT,.
\ OS-WRITE, keeps rdi, rsi and rdx.
: TERMINAL-OUT, ( -- )
   X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL
   {: next:label failed:label lost:label done:label :}
   RDI 1 IMM32,
   next X64CODE:LBL,
   RDX RDX ASM-SINK ENC-TEST-RR  C-E done JCC,
   OS-WRITE,  C-B failed JCC,
   RAX RAX ASM-SINK ENC-TEST-RR  C-E lost JCC,
   RSI RAX ASM-SINK ENC-ADD-RR  RDX RAX ASM-SINK ENC-SUB-RR
   next JMP,
   failed X64CODE:LBL,
   RAX ASM-SINK ENC-NEG
   lost X64CODE:LBL,
   RAX DATA-REG FS-ABI:ERRNO-OFF MOV-STORE,
   RAX E-FS-IO IMM64,  THROW,
   done X64CODE:LBL, ;

\ (GENIO-OUT) ( rdi = device handle, rsi = span, rdx = length ): handle 0 and a
\ busy funnel write fd 1, so a device's own output reaches the terminal. It
\ opens a frame record at entry, and a device's write runs with rsp aligned
\ for its call below the record: printers reach it at different depths.
: GENIO-HELPER, ( -- )
   LGENIOOUT @ >LABEL {: start:label :}
   X64CODE:LBL X64CODE:LBL {: term:label end:label :}
   s" (GENIO-OUT)" start LABEL>N end LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   start X64CODE:LBL,  RECORD-OPEN,
   RDI RDI ASM-SINK ENC-TEST-RR  C-E term JCC,
   RAX DATA-REG GENIO-ABI:BUSY-CELL MEM-OFF ASM-SINK ENC-MOV-RM
   RAX RAX ASM-SINK ENC-TEST-RR  C-NE term JCC,
   RAX DATA-REG GENIO-ABI:WRITE-CELL MEM-OFF ASM-SINK ENC-MOV-RM
   RSP -16 >IMM8 ASM-SINK ENC-AND-RI8
   RCX DATA-REG GENIO-ABI:ACTIVE-CELL MEM-OFF ASM-SINK ENC-MOV-RM
   RCX ASM-SINK ENC-PUSH  RCX ASM-SINK ENC-PUSH
   RDI DATA-REG GENIO-ABI:ACTIVE-CELL MEM-OFF ASM-SINK ENC-MOV-MR
   RCX 1 IMM32,  RCX DATA-REG GENIO-ABI:BUSY-CELL MEM-OFF ASM-SINK ENC-MOV-MR
   RSI R64>N G-PUSH  RDX R64>N G-PUSH
   RAX ASM-SINK ENC-CALL-REG
   RCX ZERO-REG,  RCX DATA-REG GENIO-ABI:BUSY-CELL MEM-OFF ASM-SINK ENC-MOV-MR
   RCX ASM-SINK ENC-POP
   RCX DATA-REG GENIO-ABI:ACTIVE-CELL MEM-OFF ASM-SINK ENC-MOV-MR
   ASM-SINK ENC-LEAVE
   RET,
   term X64CODE:LBL,
   TERMINAL-OUT,
   RECORD-CLOSE,  RET,
   end X64CODE:LBL, ;

\ (LEXITHOOK): the exit actions, called with the exit code in rdi; it keeps rdi
\ and the VM registers only. The vector and the owner cell are the main region's,
\ at DATA-VA; the handler chain it empties is this thread's. The thread that
\ claims EXIT-OWNER-CELL runs the vector, again on an action's `die`; any other
\ blocks for good. It opens a frame record at entry, and the vector runs with
\ rsp aligned for its call below the record: a die, an uncaught throw and the
\ image's return reach it at different depths.
: EXIT-HOOK-HELPER, ( -- )
   X64CODE:LBL X64CODE:LBL X64CODE:LBL
   {: owned:label none:label end:label :}
   s" (LEXITHOOK)" EXIT-HOOK-LBL LABEL>N end LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   EXIT-HOOK-LBL X64CODE:LBL,  RECORD-OPEN,
   R11 SHARED-DATA,
   RAX ZERO-REG,
   DATA-REG R11 EXIT-OWNER-CELL MEM-OFF ASM-SINK ENC-LOCK-CMPXCHG-MR
   RAX RAX ASM-SINK ENC-TEST-RR  C-E owned JCC,
   RAX DATA-REG ASM-SINK ENC-CMP-RR  C-E owned JCC,
   OS-PARK,
   owned X64CODE:LBL,
   RAX R11 EXIT-HOOK-CELL MOV-LOAD,
   RAX RAX ASM-SINK ENC-TEST-RR  C-E none JCC,
   RDI R11 EXIT-CODE-CELL MOV-STORE,
   RCX ZERO-REG,  RCX R11 EXIT-HOOK-CELL MOV-STORE,
   RCX DATA-REG HND-CELL MOV-STORE,
   RSP -16 >IMM8 ASM-SINK ENC-AND-RI8
   RDI ASM-SINK ENC-PUSH  RDI ASM-SINK ENC-PUSH
   RAX ASM-SINK ENC-CALL-REG
   RDI ASM-SINK ENC-POP  RSP FRAME-REG ASM-SINK ENC-MOV-RR
   none X64CODE:LBL,
   RECORD-CLOSE,  RET,
   end X64CODE:LBL, ;

\ Each entry's pushes: every scratch register its body still holds.
: SCRATCH-PUSH, ( -- )
   RAX ASM-SINK ENC-PUSH  RCX ASM-SINK ENC-PUSH  RDX ASM-SINK ENC-PUSH
   RSI ASM-SINK ENC-PUSH  RDI ASM-SINK ENC-PUSH
   R8 ASM-SINK ENC-PUSH  R9 ASM-SINK ENC-PUSH
   R10 ASM-SINK ENC-PUSH  R11 ASM-SINK ENC-PUSH ;

\ An entry's frame record, then rsp aligned for the hook's call below it: cp!
\ and ndict! reach the entries at different depths. A pad cell and the pushes
\ keep it aligned.
: REWIND-OPEN, ( -- )
   RECORD-OPEN,  RSP -16 >IMM8 ASM-SINK ENC-AND-RI8
   RSP CELL >IMM8 ASM-SINK ENC-SUB-RI8
   SCRATCH-PUSH, ;

\ At REWIND-CP-LBL rdi is the new CP; at REWIND-NDICT-LBL rax is the new ndict.
\ Both keep rax rcx rdx rsi rdi and r8-r11; a zero REWIND-CELL calls nothing.
: REWIND-HELPER, ( -- )
   X64CODE:LBL X64CODE:LBL X64CODE:LBL {: tail:label none:label end:label :}
   s" (REWIND-CP)" REWIND-CP-LBL LABEL>N REWIND-NDICT-LBL LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   s" (REWIND-NDICT)" REWIND-NDICT-LBL LABEL>N end LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   REWIND-CP-LBL X64CODE:LBL,
   REWIND-OPEN,
   RSI RDI ASM-SINK ENC-MOV-RR  RDI NDICT-REG ASM-SINK ENC-MOV-RR
   tail JMP,
   REWIND-NDICT-LBL X64CODE:LBL,
   REWIND-OPEN,
   RSI CP-REG ASM-SINK ENC-MOV-RR  RDI RAX ASM-SINK ENC-MOV-RR
   tail X64CODE:LBL,
   RCX SHARED-DATA,  RCX RCX PROVIDED-XT:REWIND-CELL MOV-LOAD,
   RCX RCX ASM-SINK ENC-TEST-RR  C-E none JCC,
   RSI PUSH,  RDI PUSH,  RCX ASM-SINK ENC-CALL-REG
   none X64CODE:LBL,
   R11 ASM-SINK ENC-POP  R10 ASM-SINK ENC-POP
   R9 ASM-SINK ENC-POP  R8 ASM-SINK ENC-POP
   RDI ASM-SINK ENC-POP  RSI ASM-SINK ENC-POP
   RDX ASM-SINK ENC-POP  RCX ASM-SINK ENC-POP  RAX ASM-SINK ENC-POP
   ASM-SINK ENC-LEAVE  RET,
   end X64CODE:LBL, ;

\ Make helper labels before the sections that branch to them. Each helper is
\ an INT record of its own, named after its entry label; the seam's rows
\ register the sample entry's, which ends at SAMPLE-END-LBL.
: HELPERS, ( -- )
   X64CODE:LBL DPBAD-CELL !  X64CODE:LBL LGENIOOUT !
   X64CODE:LBL OVERLAY-DIE-CELL !
   X64CODE:LBL X64BOOT:LEXITHOOK !
   X64CODE:LBL SAMPLE-ENTRY-CELL !  X64CODE:LBL SAMPLE-RESTORER-CELL !
   X64CODE:LBL SAMPLE-END-CELL !
   X64CODE:LBL REWIND-CP-CELL !  X64CODE:LBL REWIND-NDICT-CELL !
   INDEX-HELPERS,
   DPBAD-HELPER,  GENIO-HELPER,  EXIT-HOOK-HELPER,
   REWIND-HELPER,
   SAMPLE-ENTRY-LBL SAMPLE-RESTORER-LBL X64BOOT:SAMPLE-ENTRY,
   SAMPLE-END-LBL X64CODE:LBL, ;

\ Begins the selected code's new throw and moves to it each stamp that is RDX,
\ the count when that code landed. RAX keeps the code; writes RCX and R8.
: FINALLY-COUNT, ( -- )
   X64CODE:LBL X64CODE:LBL X64CODE:LBL {: kept:label texted:label placed:label :}
   RCX DATA-REG THROWS-CELL MOV-LOAD,
   RCX ASM-SINK ENC-INC
   RCX DATA-REG THROWS-CELL MOV-STORE,
   R8 DATA-REG STAMP-CELL MOV-LOAD,
   R8 RDX ASM-SINK ENC-CMP-RR  C-NE kept JCC,
   RCX DATA-REG STAMP-CELL MOV-STORE,
   kept X64CODE:LBL,
   R8 DATA-REG TEXT-STAMP-CELL MOV-LOAD,
   R8 RDX ASM-SINK ENC-CMP-RR  C-NE texted JCC,
   RCX DATA-REG TEXT-STAMP-CELL MOV-STORE,
   texted X64CODE:LBL,
   R8 DATA-REG PLACE-STAMP-CELL MOV-LOAD,
   R8 RDX ASM-SINK ENC-CMP-RR  C-NE placed JCC,
   RCX DATA-REG PLACE-STAMP-CELL MOV-STORE,
   placed X64CODE:LBL, ;

\ The DATA cells a hold keeps beside the code, each with its slot at off:
\ habu1.f HELD-EACH's twin.
: HELD-EACH ( n [ n n -- ] -- ) {: off:n copy :}
   REASON-ABI:TEXT-A-OFF off copy execute
   REASON-ABI:TEXT-U-OFF off CELL + copy execute
   TEXT-ORIGIN-CELL off 2 CELL * + copy execute
   FAULT-THROW-CELL off 3 CELL * + copy execute
   FAULT-ADDRESS-CELL off 4 CELL * + copy execute
   FAULT-AT-CELL off 5 CELL * + copy execute
   FAULT-OWNER-CELL off 6 CELL * + copy execute ;

: HOLD-CELL, ( n n -- ) {: cell:n at:n :}
   RCX DATA-REG cell MOV-LOAD,  RCX RSP at MOV-STORE, ;

: GIVE-CELL, ( n n -- ) {: cell:n at:n :}
   RCX RSP at MOV-LOAD,  RCX DATA-REG cell MOV-STORE, ;

\ The held text's origin among HELD-EACH's slots, which start at off.
: HELD-ORIGIN ( n -- n ) 2 CELL * + ;

\ At the body's throw landing, code rax and the frame's held slots at rsp+off,
\ CODE then HELD-EACH's: habu1.f BHOLD-TEXT's twin. It writes rcx and rdx.
: HOLD-TEXT, ( n -- ) {: off:n :}
   X64CODE:LBL {: done:label :}
   RAX RSP off MOV-STORE,
   RAX RAX ASM-SINK ENC-TEST-RR  C-E done JCC,
   RCX DATA-REG HOLDS-CELL MOV-LOAD,  RCX ASM-SINK ENC-INC
   RCX DATA-REG HOLDS-CELL MOV-STORE,
   RCX ZERO-REG,  RCX RSP off CELL + HELD-ORIGIN MOV-STORE,
   RCX DATA-REG REASON-ABI:CODE-OFF MOV-LOAD,
   RCX RAX ASM-SINK ENC-CMP-RR  C-NE done JCC,
   RCX DATA-REG TEXT-STAMP-CELL MOV-LOAD,  RDX DATA-REG THROWS-CELL MOV-LOAD,
   RCX RDX ASM-SINK ENC-CMP-RR  C-NE done JCC,
   off CELL + [: HOLD-CELL, ;] HELD-EACH
   done X64CODE:LBL, ;

\ With a nonzero code rax going on and a hold at rsp+off, counts one hold fewer
\ and puts a held text's cells back with TEXT-STAMP the kept count rdx: habu1.f
\ BGIVE-TEXT's twin. It writes rcx.
: GIVE-TEXT, ( n -- ) {: off:n :}
   X64CODE:LBL {: done:label :}
   RCX RSP off MOV-LOAD,
   RCX RCX ASM-SINK ENC-TEST-RR  C-E done JCC,
   RCX DATA-REG HOLDS-CELL MOV-LOAD,  RCX ASM-SINK ENC-DEC
   RCX DATA-REG HOLDS-CELL MOV-STORE,
   RCX RSP off CELL + HELD-ORIGIN MOV-LOAD,
   RCX RCX ASM-SINK ENC-TEST-RR  C-E done JCC,
   RCX RSP off MOV-LOAD,  RCX DATA-REG REASON-ABI:CODE-OFF MOV-STORE,
   off CELL + [: GIVE-CELL, ;] HELD-EACH
   RDX DATA-REG TEXT-STAMP-CELL MOV-STORE,
   done X64CODE:LBL, ;

\ finally ( xt xt -- ): run the body under CAUGHT-HELD, and then the cleanup
\ under another outside it; the cleanup's nonzero code replaces the body's only
\ when that is 0; then rethrow the code unless it is 0. Frame: [0] cleanup |
\ [CELL] code | [2*CELL] halt, the HALT-UNWIND-CELL value the body's throw
\ carried: the frame takes the cell and clears it while the cleanup runs, a
\ halt that begins inside the cleanup lands in the frame keeping the body's
\ code, and a halt taken here is set again and the code thrown on, even 0.
\ [3*CELL] keeps the throw count when the selected code landed.
\ [4*CELL] the held CODE, 0 for none | [5*CELL..12*CELL] HELD-EACH's cells: the
\ body's throw lands out of line, holding its text there (HOLD-TEXT,) while the
\ cleanup runs, which the code going on takes back (GIVE-TEXT,). A cleanup's
\ code kept because the body's was 0 holds none.
: FINALLY, ( -- )
   X64CODE:LBL X64CODE:LBL X64CODE:LBL {: keep:label calm:label throw:label :}
   X64CODE:LBL X64CODE:LBL {: given:label pop:label :}
   RAX POP,
   RSP 12 CELL * >IMM8 ASM-SINK ENC-SUB-RI8
   RAX RSP 0 MOV-STORE,
   12 CELL * CATCH-RUN,  X64CODE:LBL {: thrown:label landed:label :}
   landed X64CODE:LBL,
   RAX RSP CELL MOV-STORE,
   RCX DATA-REG THROWS-CELL MOV-LOAD,  RCX RSP 3 CELL * MOV-STORE,
   RCX DATA-REG HALT-UNWIND-CELL MOV-LOAD,  RCX RSP 2 CELL * MOV-STORE,
   RCX ZERO-REG,  RCX DATA-REG HALT-UNWIND-CELL MOV-STORE,
   RAX RSP 0 MOV-LOAD,  RAX PUSH,  12 CELL * CAUGHT-HELD,
   RAX RAX ASM-SINK ENC-TEST-RR  C-E keep JCC,
   RCX RSP CELL MOV-LOAD,
   RCX RCX ASM-SINK ENC-TEST-RR  C-NE keep JCC,
   RAX RSP CELL MOV-STORE,                       \ the body's code was 0
   RCX DATA-REG THROWS-CELL MOV-LOAD,  RCX RSP 3 CELL * MOV-STORE,
   RCX ZERO-REG,  RCX RSP 4 CELL * MOV-STORE,
   keep X64CODE:LBL,
   RCX DATA-REG HALT-UNWIND-CELL MOV-LOAD,
   RCX RCX ASM-SINK ENC-TEST-RR  C-E calm JCC,
   RCX RSP 2 CELL * MOV-STORE,                   \ a halt begun in the cleanup
   calm X64CODE:LBL,
   RAX RSP CELL MOV-LOAD,  RCX RSP 2 CELL * MOV-LOAD,
   RDX RSP 3 CELL * MOV-LOAD,
   RCX DATA-REG HALT-UNWIND-CELL MOV-STORE,      \ the halt taken, 0 when none
   RCX RCX ASM-SINK ENC-TEST-RR  C-NE throw JCC,
   RAX RAX ASM-SINK ENC-TEST-RR  C-E pop JCC,
   throw X64CODE:LBL,
   RAX RAX ASM-SINK ENC-TEST-RR  C-E given JCC,
   4 CELL * GIVE-TEXT,
   given X64CODE:LBL,  RSP 12 CELL * >IMM8 ASM-SINK ENC-ADD-RI8
   FINALLY-COUNT,  RETHROW,
   thrown X64CODE:LBL,  4 CELL * HOLD-TEXT,  landed JMP,
   pop X64CODE:LBL,  RSP 12 CELL * >IMM8 ASM-SINK ENC-ADD-RI8 ;

\ c2-invoke ( body cleanup finish -- ): habu1.f BC2-INVOKE's twin. Frame:
\ [0] cleanup | [CELL] finisher | [2*CELL] code | [3*CELL] halt |
\ [4*CELL] the selected code's throw count | [5*CELL] the held CODE, 0 for
\ none | [6*CELL..13*CELL] HELD-EACH's cells | [13*CELL] unused. The cleanup's
\ nonzero code replaces the body's only when that is 0, and then holds none. A
\ halt is taken and resumed as FINALLY, does, one begun inside the cleanup
\ included, and the finisher runs with the cell clear. The body's throw holds
\ its text as FINALLY,'s does, taken back before the finisher runs, which can
\ throw past this frame (TASK:HALT-UNWIND).
: C2-INVOKE, ( -- )
   X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL
      {: clean:label calm:label throw:label given:label done:label :}
   RAX POP,
   RSP 14 CELL * >IMM8 ASM-SINK ENC-SUB-RI8
   RAX RSP CELL MOV-STORE,
   RAX POP,  RAX RSP 0 MOV-STORE,
   14 CELL * CATCH-RUN,  X64CODE:LBL {: thrown:label landed:label :}
   landed X64CODE:LBL,
   RAX RSP 2 CELL * MOV-STORE,
   RCX DATA-REG THROWS-CELL MOV-LOAD,  RCX RSP 4 CELL * MOV-STORE,
   RCX DATA-REG HALT-UNWIND-CELL MOV-LOAD,  RCX RSP 3 CELL * MOV-STORE,
   RCX ZERO-REG,  RCX DATA-REG HALT-UNWIND-CELL MOV-STORE,
   RAX RSP 0 MOV-LOAD,  RAX PUSH,  14 CELL * CAUGHT-HELD,
   RAX RAX ASM-SINK ENC-TEST-RR  C-E clean JCC,
   RCX RSP 2 CELL * MOV-LOAD,
   RCX RCX ASM-SINK ENC-TEST-RR  C-NE clean JCC,
   RAX RSP 2 CELL * MOV-STORE,                   \ the body's code was 0
   RCX DATA-REG THROWS-CELL MOV-LOAD,  RCX RSP 4 CELL * MOV-STORE,
   RCX ZERO-REG,  RCX RSP 5 CELL * MOV-STORE,
   clean X64CODE:LBL,
   RCX DATA-REG HALT-UNWIND-CELL MOV-LOAD,
   RCX RCX ASM-SINK ENC-TEST-RR  C-E calm JCC,
   RCX RSP 3 CELL * MOV-STORE,                   \ a halt begun in the cleanup
   RCX ZERO-REG,  RCX DATA-REG HALT-UNWIND-CELL MOV-STORE,
   calm X64CODE:LBL,
   RAX RSP 2 CELL * MOV-LOAD,
   RAX RAX ASM-SINK ENC-TEST-RR  C-E given JCC,
   RDX RSP 4 CELL * MOV-LOAD,  5 CELL * GIVE-TEXT,
   given X64CODE:LBL,  RAX PUSH,
   RAX RSP CELL MOV-LOAD,  14 CELL * INVOKE,
   RAX RSP 2 CELL * MOV-LOAD,  RCX RSP 3 CELL * MOV-LOAD,
   RDX RSP 4 CELL * MOV-LOAD,
   RSP 14 CELL * >IMM8 ASM-SINK ENC-ADD-RI8
   RCX DATA-REG HALT-UNWIND-CELL MOV-STORE,      \ the halt taken, 0 when none
   RCX RCX ASM-SINK ENC-TEST-RR  C-NE throw JCC,
   RAX RAX ASM-SINK ENC-TEST-RR  C-E done JCC,
   throw X64CODE:LBL,  FINALLY-COUNT,  RETHROW,
   thrown X64CODE:LBL,  5 CELL * HOLD-TEXT,  landed JMP,
   done X64CODE:LBL, ;

: C2-INIT-STOW, ( -- )
   X64CODE:LBL X64CODE:LBL X64CODE:LBL {: bad:label copy:label done:label :}
   R8 POP,  R9 POP,  R10 POP,  R11 POP,  RDI POP,
   R11 0 >IMM8 ASM-SINK ENC-CMP-RI8  C-LE bad JCC,
   R10 0 >IMM8 ASM-SINK ENC-CMP-RI8  C-LE bad JCC,
   R9 8 >IMM8 ASM-SINK ENC-CMP-RI8  C-NE bad JCC,
   RAX R11 ASM-SINK ENC-MOV-RR
   RAX 3 >IMM8 ASM-SINK ENC-SHL-RI8
   RAX R10 ASM-SINK ENC-CMP-RR  C-NE bad JCC,
   RAX DSP ASM-SINK ENC-MOV-RR
   RAX R10 ASM-SINK ENC-SUB-RR
   RAX 16 >IMM8 ASM-SINK ENC-SUB-RI8
   RCX RAX 0 MEM-OFF ASM-SINK ENC-MOV-RM
   RDX RAX 8 MEM-OFF ASM-SINK ENC-MOV-RM
   RCX RCX ASM-SINK ENC-TEST-RR  C-E bad JCC,
   RCX 7 >IMM32 ASM-SINK ENC-TEST-RI32  C-NE bad JCC,
   RDX R10 ASM-SINK ENC-CMP-RR  C-L bad JCC,
   RAX R8 0 MEM-OFF ASM-SINK ENC-MOV-RM
   RAX 1 >IMM8 ASM-SINK ENC-CMP-RI8  C-NE bad JCC,
   RCX R8 16 MEM-OFF ASM-SINK ENC-MOV-MR
   R10 R8 24 MEM-OFF ASM-SINK ENC-MOV-MR
   RDX R8 40 MEM-OFF ASM-SINK ENC-MOV-MR
   RAX 2 IMM32,  RAX R8 0 MEM-OFF ASM-SINK ENC-MOV-MR
   copy X64CODE:LBL,
      RSI POP,
      RAX R11 ASM-SINK ENC-MOV-RR
      RAX ASM-SINK ENC-DEC
      RAX 3 >IMM8 ASM-SINK ENC-SHL-RI8
      RAX RCX ASM-SINK ENC-ADD-RR
      RSI RAX 0 MEM-OFF ASM-SINK ENC-MOV-MR
      R11 ASM-SINK ENC-DEC  C-NE copy JCC,
   RSI POP,  R10 PUSH,  RDI PUSH,  done JMP,
   bad X64CODE:LBL,
   RAX -6101 IMM64,
   THROW,
   done X64CODE:LBL, ;

: C2-RECORDS-STOW, ( -- )
   X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL
   {: bad:label discard:label first:label copy:label cell-copy:label done:label exit-code:label :}
   R8 POP,  R9 POP,  R10 POP,  R11 POP,  RDI POP,
   R11 0 >IMM8 ASM-SINK ENC-CMP-RI8  C-LE bad JCC,
   R10 0 >IMM8 ASM-SINK ENC-CMP-RI8  C-LE bad JCC,
   R9 8 >IMM8 ASM-SINK ENC-CMP-RI8  C-NE bad JCC,
   RAX R11 ASM-SINK ENC-MOV-RR
   RAX 3 >IMM8 ASM-SINK ENC-SHL-RI8
   RAX R10 ASM-SINK ENC-CMP-RR  C-NE bad JCC,
   RAX DSP ASM-SINK ENC-MOV-RR
   RAX R10 ASM-SINK ENC-SUB-RR
   RAX 24 >IMM8 ASM-SINK ENC-SUB-RI8
   RCX RAX 0 MEM-OFF ASM-SINK ENC-MOV-RM
   RDX RAX 8 MEM-OFF ASM-SINK ENC-MOV-RM
   R9 RAX 16 MEM-OFF ASM-SINK ENC-MOV-RM
   RCX RCX ASM-SINK ENC-TEST-RR  C-E bad JCC,
   RCX 7 >IMM32 ASM-SINK ENC-TEST-RI32  C-NE bad JCC,
   R9 0 >IMM8 ASM-SINK ENC-CMP-RI8  C-L bad JCC,
   RDX 0 >IMM8 ASM-SINK ENC-CMP-RI8  C-L bad JCC,
   RDX R8 40 MEM-OFF ASM-SINK ENC-MOV-MR
   RAX RDX ASM-SINK ENC-MOV-RR
   RDX ZERO-REG,
   R10 ASM-SINK ENC-DIV
   R9 RAX ASM-SINK ENC-CMP-RR  C-A bad JCC,
   RAX R8 0 MEM-OFF ASM-SINK ENC-MOV-RM
   RAX 1 >IMM8 ASM-SINK ENC-CMP-RI8  C-NE bad JCC,
   RCX R8 16 MEM-OFF ASM-SINK ENC-MOV-MR
   RAX R9 ASM-SINK ENC-MOV-RR
   RAX R10 ASM-SINK ENC-IMUL-RR
   RAX R8 24 MEM-OFF ASM-SINK ENC-MOV-MR
   RAX 2 IMM32,  RAX R8 0 MEM-OFF ASM-SINK ENC-MOV-MR
   R9 R9 ASM-SINK ENC-TEST-RR  C-NE first JCC,
   discard X64CODE:LBL,
      RSI POP,
      R11 ASM-SINK ENC-DEC  C-NE discard JCC,
      done JMP,
   first X64CODE:LBL,
      RSI POP,
      RAX R11 ASM-SINK ENC-MOV-RR
      RAX ASM-SINK ENC-DEC
      RAX 3 >IMM8 ASM-SINK ENC-SHL-RI8
      RAX RCX ASM-SINK ENC-ADD-RR
      RSI RAX 0 MEM-OFF ASM-SINK ENC-MOV-MR
      R11 ASM-SINK ENC-DEC  C-NE first JCC,
   R9 ASM-SINK ENC-DEC  C-E done JCC,
   RAX RCX ASM-SINK ENC-MOV-RR
   RAX R10 ASM-SINK ENC-ADD-RR
   copy X64CODE:LBL,
      RDX RCX ASM-SINK ENC-MOV-RR
      R11 R10 ASM-SINK ENC-MOV-RR
      R11 3 >IMM8 ASM-SINK ENC-SHR-RI8
   cell-copy X64CODE:LBL,
      RSI RDX 0 MEM-OFF ASM-SINK ENC-MOV-RM
      RSI RAX 0 MEM-OFF ASM-SINK ENC-MOV-MR
      RDX 8 >IMM8 ASM-SINK ENC-ADD-RI8
      RAX 8 >IMM8 ASM-SINK ENC-ADD-RI8
      R11 ASM-SINK ENC-DEC  C-NE cell-copy JCC,
      R9 ASM-SINK ENC-DEC  C-NE copy JCC,
   done X64CODE:LBL,
   RSI POP,  RSI POP,
   RAX R8 24 MEM-OFF ASM-SINK ENC-MOV-RM
   RDX ZERO-REG,
   R10 ASM-SINK ENC-DIV
   RAX PUSH,  RDI PUSH,  exit-code JMP,
   bad X64CODE:LBL,
   RAX -6101 IMM64,
   THROW,
   exit-code X64CODE:LBL, ;

\ A file or closed text owns a pool stack. Its catch lives on the caller's
\ stack, with this frame above it; A holds the file xt or the text's address.
0 constant CLOSED-A
8 constant CLOSED-U
16 constant CLOSED-DSP
24 constant CLOSED-BASE
32 constant CLOSED-CAP
40 constant CLOSED-SEG
48 constant CLOSED-BYTES
\ The arm is the catch's xt, so it opens a frame record, as a body that calls
\ does, and its INVOKE is 16-byte aligned. CLOSED-CALL,'s frame lies above the
\ arm's record, its return address and the catch frame.
STACK-ABI:CATCH-BYTES CELL + CELL + constant CLOSED-ARM-OFF

: CLOSED-ARM, ( bool -- )
   {: text:bool :}
   RECORD-OPEN,
   RDX RSP CLOSED-ARM-OFF CLOSED-SEG + MOV-LOAD,
   RDX DATA-REG STACK-ABI:BASE-CELL MOV-STORE,
   RCX STACK-ABI:PAGE-BYTES IMM32,
   RCX DATA-REG STACK-ABI:CAP-CELL MOV-STORE,
   DSP RDX ASM-SINK ENC-MOV-RR
   RAX RSP CLOSED-ARM-OFF CLOSED-A + MOV-LOAD,
   text if
      RAX PUSH,
      RAX RSP CLOSED-ARM-OFF CLOSED-U + MOV-LOAD,  RAX PUSH,
      RAX DATA-REG PROVIDED-XT:EVALUATE-CLOSED-CELL MOV-LOAD,
   then
   CLOSED-ARM-OFF CLOSED-BYTES + INVOKE,
   RECORD-CLOSE,  RET, ;

\ The arms, records of their own, so each opens its frame record at its unit's
\ start: CLOSED-CALL, passes a file's or a text's arm to its catch.
variable FILE-ARM-CELL
variable TEXT-ARM-CELL
: CLOSED-ARMS, ( -- )
   X64CODE:LBL X64CODE:LBL X64CODE:LBL {: file:label text:label end:label :}
   file LABEL>N FILE-ARM-CELL !  text LABEL>N TEXT-ARM-CELL !
   s" (SOURCE-FILE-ARM)" file LABEL>N text LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   s" (EVALUATE-CLOSED-ARM)" text LABEL>N end LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   file X64CODE:LBL,  false CLOSED-ARM,
   text X64CODE:LBL,  true CLOSED-ARM,
   end X64CODE:LBL, ;

\ The idle stack's first cell links the pool. Mapping follows boot-x64's
\ guarded allocation: an inaccessible page lies on each side of the aligned
\ 64 KiB data extent. The source and caller descriptor wait in a machine frame
\ across mmap and across the guarded call. The loader or interpreter checks
\ the child stack's result; this emitter restores the caller and rethrows. Its
\ frame record opens at entry, before the guard.
: CLOSED-CALL, ( bool -- )
   {: text:bool :}
   X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL
   {: have:label take:label map-fail:label done:label :}
   text if TEXT-ARM-CELL else FILE-ARM-CELL then @ >LABEL {: arm:label :}
   RECORD-OPEN,
   text if s" evaluate-closed" else s" source-file-run" then TASK-GUARD,
   RSP CLOSED-BYTES >IMM8 ASM-SINK ENC-SUB-RI8
   text if RAX POP,  RAX RSP CLOSED-U MOV-STORE, then
   RAX POP,  RAX RSP CLOSED-A MOV-STORE,
   DSP RSP CLOSED-DSP MOV-STORE,
   RAX DATA-REG STACK-ABI:BASE-CELL MOV-LOAD,
   RAX RSP CLOSED-BASE MOV-STORE,
   RAX DATA-REG STACK-ABI:CAP-CELL MOV-LOAD,
   RAX RSP CLOSED-CAP MOV-STORE,
   RAX DATA-REG CLOSED-FREE-CELL MOV-LOAD,
   RAX RAX ASM-SINK ENC-TEST-RR  C-NE have JCC,
   STACK-ABI:PAGE-BYTES 4 * MAP-RESERVE,  C-B map-fail JCC,
   RDI RAX STACK-ABI:PAGE-BYTES 2 * 1- MEM-OFF ASM-SINK ENC-LEA
   RDI STACK-ABI:PAGE-BYTES negate >IMM32 ASM-SINK ENC-AND-RI32
   STACK-ABI:PAGE-BYTES MAP-COMMIT,
   RAX RDI ASM-SINK ENC-CMP-RR  C-NE map-fail JCC,
   take JMP,
   have X64CODE:LBL,
   RCX RAX 0 MOV-LOAD,
   RCX DATA-REG CLOSED-FREE-CELL MOV-STORE,
   take X64CODE:LBL,
   RAX RSP CLOSED-SEG MOV-STORE,
   RAX arm MOVABS,  RAX PUSH,
   CLOSED-BYTES CAUGHT-HELD,
   RCX RSP CLOSED-BASE MOV-LOAD,
   RCX DATA-REG STACK-ABI:BASE-CELL MOV-STORE,
   RCX RSP CLOSED-CAP MOV-LOAD,
   RCX DATA-REG STACK-ABI:CAP-CELL MOV-STORE,
   DSP RSP CLOSED-DSP MOV-LOAD,
   RDX RSP CLOSED-SEG MOV-LOAD,
   RCX DATA-REG CLOSED-FREE-CELL MOV-LOAD,
   RCX RDX 0 MOV-STORE,
   RDX DATA-REG CLOSED-FREE-CELL MOV-STORE,
   RSP CLOSED-BYTES >IMM8 ASM-SINK ENC-ADD-RI8
   RAX RAX ASM-SINK ENC-TEST-RR  C-E done JCC,
   RETHROW,
   done JMP,
   map-fail X64CODE:LBL,
   S\" hb: cannot map guarded VM stack\n" EXIT-STATUS:SYSTEM STDERR-EXIT,
   done X64CODE:LBL,
   RECORD-CLOSE, ;

\ The message and LF on fd 2 when its length is positive. The rc waits on the
\ machine stack, and the LF is a cell pushed there for its write.
: DIE-TEXT, ( -- )
   X64CODE:LBL {: quiet:label :}
   RAX POP,  RDX POP,  RSI POP,
   RAX ASM-SINK ENC-PUSH
   RDX RDX ASM-SINK ENC-TEST-RR  C-LE quiet JCC,
   RDI STDERR IMM32,  OS-WRITE,
   RCX STR:LF IMM32,  RCX ASM-SINK ENC-PUSH
   RDI STDERR IMM32,  RSI RSP ASM-SINK ENC-MOV-RR  RDX 1 IMM32,  OS-WRITE,
   RCX ASM-SINK ENC-POP
   quiet X64CODE:LBL, ;

\ die ( ^u8 n n -- ): the text, then the exit actions, then the exit. Its row
\ opens a frame record, never closed, since it never returns.
: DIE, ( -- )
   DIE-TEXT,
   RDI ASM-SINK ENC-POP  EXIT-HOOK-LBL CALL,
   0 RC-EXIT, ;

\ die-closed ( ^u8 n n -- ): the text, then the exit; no exit hook runs.
: DIE-CLOSED, ( -- )
   DIE-TEXT,  RDI ASM-SINK ENC-POP  0 RC-EXIT, ;

\ A defining word's CREATE calls the captured source-owned writer. The outer
\ keyword has its own hook/registrar tail; this primitive shares its row work.
\ Its row's frame record opens before the guard.
: CREATE-BODY ( -- )
   s" create" TASK-GUARD,
   RAX DATA-REG CREATEP-CELL MOV-LOAD,
   RAX ASM-SINK ENC-CALL-REG ;

\ A source token's scope is a dictionary-record lookup. The one-wordlist
\ FIND-LBL helper also serves the public search rows; using it here keeps
\ package, qualified and used-public names on the same name-folding path.
64 constant SCOPE-FRAME
0 constant SF-TOKEN
8 constant SF-LEN
16 constant SF-BOUND
24 constant SF-USED
32 constant SF-USED2
40 constant SF-COLON
48 constant SF-INDEX
56 constant SF-QUAL-PUB

\ bare-scope-find ( ^u8 n -- bound used used2 flags ). A qualified name
\ searches the namespace record's public wid. Bare names search the open
\ private/public wids, the enclosing package's (layout.f ENCLOSING) while a
\ part is open, then global, while the used publics are collected
\ independently. Two distinct used records set flag 2 and bind neither when
\ the primary search missed; a bound seeded primitive sets flag 1.
: SCOPE-FIND-BODY ( -- )
   X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL
   X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL
   X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL
   X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL
   X64CODE:LBL X64CODE:LBL
   {: colon-scan:label colon-hit:label bare:label qual-scan:label
      qual-find:label primary-done:label pub:label enclosing-pri:label
      enclosing-pub:label global:label
      used-loop:label used-next:label used-first:label used-done:label
      bound:label seed-done:label push-out:label qual-bad:label seed-skip:label :}
   RSI POP,  RDI POP,
   RSP SCOPE-FRAME >IMM8 ASM-SINK ENC-SUB-RI8
   RDI RSP SF-TOKEN MOV-STORE,  RSI RSP SF-LEN MOV-STORE,
   RAX ZERO-REG,
   RAX RSP SF-BOUND MOV-STORE,
   RAX RSP SF-USED MOV-STORE,
   RAX RSP SF-USED2 MOV-STORE,
   RAX RSP SF-INDEX MOV-STORE,
   RAX -1 IMM64,  RAX RSP SF-COLON MOV-STORE,
   RCX ZERO-REG,
   colon-scan X64CODE:LBL,
   RCX RSI ASM-SINK ENC-CMP-RR  C-GE bare JCC,
   RAX RDI RCX 1 0 MEM-IDX ASM-SINK ENC-MOVZX-8-RM
   RAX $3A >IMM8 ASM-SINK ENC-CMP-RI8  C-E colon-hit JCC,
   RCX ASM-SINK ENC-INC  colon-scan JMP,
   colon-hit X64CODE:LBL,
   RCX RSP SF-COLON MOV-STORE,
   RCX RCX ASM-SINK ENC-TEST-RR  C-E bare JCC,
   R8 RCX 1 MEM-OFF ASM-SINK ENC-LEA
   R8 RSI ASM-SINK ENC-CMP-RR  C-GE bare JCC,
   qual-scan X64CODE:LBL,
   R8 RSI ASM-SINK ENC-CMP-RR  C-GE qual-find JCC,
   RAX RDI R8 1 0 MEM-IDX ASM-SINK ENC-MOVZX-8-RM
   RAX $3A >IMM8 ASM-SINK ENC-CMP-RI8  C-E qual-bad JCC,
   R8 ASM-SINK ENC-INC  qual-scan JMP,
   qual-find X64CODE:LBL,
   RSI RCX ASM-SINK ENC-MOV-RR
   HEAD-ROW-LBL CALL,
   RAX RAX ASM-SINK ENC-TEST-RR  C-E primary-done JCC,
   RDX RAX REC-CODE MOV-LOAD,
   RDX RSP SF-QUAL-PUB MOV-STORE,
   RCX RSP SF-COLON MOV-LOAD,
   RDI RSP SF-TOKEN MOV-LOAD,
   RDI RDI RCX 1 1 MEM-IDX ASM-SINK ENC-LEA
   RSI RSP SF-LEN MOV-LOAD,
   RSI RCX ASM-SINK ENC-SUB-RR
   RSI ASM-SINK ENC-DEC
   FIND-LBL CALL,
   RAX RSP SF-BOUND MOV-STORE,
   RAX RAX ASM-SINK ENC-TEST-RR  C-NE primary-done JCC,
   RDX RSP SF-QUAL-PUB MOV-LOAD,
   RCX DATA-REG PKG-PUB-CELL MOV-LOAD,
   RDX RCX ASM-SINK ENC-CMP-RR  C-NE primary-done JCC,
   RCX RSP SF-COLON MOV-LOAD,
   RDI RSP SF-TOKEN MOV-LOAD,
   RDI RDI RCX 1 1 MEM-IDX ASM-SINK ENC-LEA
   RSI RSP SF-LEN MOV-LOAD,
   RSI RCX ASM-SINK ENC-SUB-RR
   RSI ASM-SINK ENC-DEC
   RDX BOOT:GLOBAL-WL-CELL CELL@,  FIND-LBL CALL,
   RAX RSP SF-BOUND MOV-STORE,
   primary-done JMP,
   qual-bad X64CODE:LBL,
   primary-done X64CODE:LBL,
   RAX RSP SF-COLON MOV-LOAD,
   RAX -1 >IMM8 ASM-SINK ENC-CMP-RI8  C-NE used-done JCC,
   used-loop JMP,
   bare X64CODE:LBL,
   RDI RSP SF-TOKEN MOV-LOAD,  RSI RSP SF-LEN MOV-LOAD,
   RDX DATA-REG PKG-PRI-CELL MOV-LOAD,
   RDX RDX ASM-SINK ENC-TEST-RR  C-E pub JCC,
   FIND-LBL CALL,
   RAX RAX ASM-SINK ENC-TEST-RR  C-NE bound JCC,
   pub X64CODE:LBL,
   RDX DATA-REG PKG-PUB-CELL MOV-LOAD,
   RDX RDX ASM-SINK ENC-TEST-RR  C-E enclosing-pri JCC,
   FIND-LBL CALL,
   RAX RAX ASM-SINK ENC-TEST-RR  C-NE bound JCC,
   enclosing-pri X64CODE:LBL,
   RDX DATA-REG ENCLOSING:PRI MOV-LOAD,
   RDX RDX ASM-SINK ENC-TEST-RR  C-E enclosing-pub JCC,
   FIND-LBL CALL,
   RAX RAX ASM-SINK ENC-TEST-RR  C-NE bound JCC,
   enclosing-pub X64CODE:LBL,
   RDX DATA-REG ENCLOSING:PUB MOV-LOAD,
   RDX RDX ASM-SINK ENC-TEST-RR  C-E global JCC,
   FIND-LBL CALL,
   RAX RAX ASM-SINK ENC-TEST-RR  C-NE bound JCC,
   global X64CODE:LBL,
   RDX BOOT:GLOBAL-WL-CELL CELL@,
   FIND-LBL CALL,
   bound X64CODE:LBL,
   RAX RSP SF-BOUND MOV-STORE,
   RAX RSP SF-COLON MOV-LOAD,
   RAX -1 >IMM8 ASM-SINK ENC-CMP-RI8  C-NE used-done JCC,
   used-loop X64CODE:LBL,
   RCX RSP SF-INDEX MOV-LOAD,
   RAX DATA-REG USE-DEPTH-CELL MOV-LOAD,
   RCX RAX ASM-SINK ENC-CMP-RR  C-GE used-done JCC,
   RDX DATA-REG RCX CELL USE-WIDS-OFF MEM-IDX ASM-SINK ENC-MOV-RM
   RDI RSP SF-TOKEN MOV-LOAD,  RSI RSP SF-LEN MOV-LOAD,
   FIND-LBL CALL,
   RAX RAX ASM-SINK ENC-TEST-RR  C-E used-next JCC,
   RCX RSP SF-USED MOV-LOAD,
   RCX RCX ASM-SINK ENC-TEST-RR  C-E used-first JCC,
   RAX RCX ASM-SINK ENC-CMP-RR  C-E used-next JCC,
   RAX RSP SF-USED2 MOV-STORE,
   used-done JMP,
   used-first X64CODE:LBL,
   RAX RSP SF-USED MOV-STORE,
   used-next X64CODE:LBL,
   RCX RSP SF-INDEX MOV-LOAD,
   RCX ASM-SINK ENC-INC
   RCX RSP SF-INDEX MOV-STORE,
   used-loop JMP,
   used-done X64CODE:LBL,
   RAX RSP SF-BOUND MOV-LOAD,
   RAX RAX ASM-SINK ENC-TEST-RR  C-NE push-out JCC,
   RCX RSP SF-USED2 MOV-LOAD,
   RCX RCX ASM-SINK ENC-TEST-RR  C-NE push-out JCC,
   RAX RSP SF-USED MOV-LOAD,
   push-out X64CODE:LBL,
   RCX ZERO-REG,
   RDX RSP SF-USED2 MOV-LOAD,
   RDX RDX ASM-SINK ENC-TEST-RR  C-E seed-done JCC,
   RCX 2 IMM32,
   seed-done X64CODE:LBL,
   RAX RAX ASM-SINK ENC-TEST-RR  C-E seed-skip JCC,
   RDX RAX ASM-SINK ENC-MOV-RR
   RDX DBASE-AT ASM-SINK ENC-SUB-RM
   SCOPE-SEED-LBL CALL,
   RDX R8 ASM-SINK ENC-CMP-RR  C-AE seed-skip JCC,
   RCX 1 >IMM8 ASM-SINK ENC-OR-RI8
   seed-skip X64CODE:LBL,
   RAX PUSH,
   RAX RSP SF-USED MOV-LOAD,  RAX PUSH,
   RAX RSP SF-USED2 MOV-LOAD,  RAX PUSH,
   RCX PUSH,
   RSP SCOPE-FRAME >IMM8 ASM-SINK ENC-ADD-RI8 ;

\ parse-name follows the shared source cursor. Whitespace is every byte at
\ or below space; on exhaustion the previous token cells remain untouched.
: PARSE-NAME-BODY ( -- )
   X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL
   {: skip:label scan:label found:label none:label done:label finish:label :}
   RAX DATA-REG INP-CELL MOV-LOAD,
   RDX DATA-REG INE-CELL MOV-LOAD,
   skip X64CODE:LBL,
   RAX RDX ASM-SINK ENC-CMP-RR  C-GE none JCC,
   RCX RAX MEM-AT ASM-SINK ENC-MOVZX-8-RM
   RCX 32 >IMM8 ASM-SINK ENC-CMP-RI8  C-A found JCC,
   RAX ASM-SINK ENC-INC  skip JMP,
   found X64CODE:LBL,
   RSI RAX ASM-SINK ENC-MOV-RR
   RSI DATA-REG TKA-CELL MOV-STORE,
   scan X64CODE:LBL,
   RAX RDX ASM-SINK ENC-CMP-RR  C-GE done JCC,
   RCX RAX MEM-AT ASM-SINK ENC-MOVZX-8-RM
   RCX 32 >IMM8 ASM-SINK ENC-CMP-RI8  C-BE done JCC,
   RAX ASM-SINK ENC-INC  scan JMP,
   done X64CODE:LBL,
   RAX DATA-REG INP-CELL MOV-STORE,
   RCX RAX ASM-SINK ENC-MOV-RR
   RCX RSI ASM-SINK ENC-SUB-RR
   RCX DATA-REG TKL-CELL MOV-STORE,
   RAX TOKENS-CELL CELL@,  RAX ASM-SINK ENC-INC  RAX TOKENS-CELL CELL!,
   RSI PUSH,  RCX PUSH,
   finish JMP,
   none X64CODE:LBL,
   RAX DATA-REG INP-CELL MOV-STORE,
   RAX PUSH,
   RAX ZERO-REG,  RAX PUSH,
   finish X64CODE:LBL, ;

\ bare-tok-imm? asks the primary scope only: a used public does not make a
\ token immediate to a checked body. FIND-LBL supplies the same folded-name
\ record lookup as bare-scope-find; the immediate flag is its DNAME-IMM bit
\ folded to 2.
: TOK-IMM-BODY ( -- )
   X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL
   X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL
   X64CODE:LBL X64CODE:LBL
   {: scan:label colon:label bare:label qual-scan:label qual-find:label
      pub:label enclosing-pri:label enclosing-pub:label global:label
      result:label miss:label done:label :}
   RSI POP,  RDI POP,
   RSP 32 >IMM8 ASM-SINK ENC-SUB-RI8
   RDI RSP 0 MOV-STORE,  RSI RSP 8 MOV-STORE,
   RCX ZERO-REG,
   scan X64CODE:LBL,
   RCX RSI ASM-SINK ENC-CMP-RR  C-GE bare JCC,
   RAX RDI RCX 1 0 MEM-IDX ASM-SINK ENC-MOVZX-8-RM
   RAX $3A >IMM8 ASM-SINK ENC-CMP-RI8  C-E colon JCC,
   RCX ASM-SINK ENC-INC  scan JMP,
   colon X64CODE:LBL,
   RCX RSP 16 MOV-STORE,
   RCX RCX ASM-SINK ENC-TEST-RR  C-E bare JCC,
   R8 RCX 1 MEM-OFF ASM-SINK ENC-LEA
   R8 RSI ASM-SINK ENC-CMP-RR  C-GE bare JCC,
   qual-scan X64CODE:LBL,
   R8 RSI ASM-SINK ENC-CMP-RR  C-GE qual-find JCC,
   RAX RDI R8 1 0 MEM-IDX ASM-SINK ENC-MOVZX-8-RM
   RAX $3A >IMM8 ASM-SINK ENC-CMP-RI8  C-E miss JCC,
   R8 ASM-SINK ENC-INC  qual-scan JMP,
   qual-find X64CODE:LBL,
   RSI RCX ASM-SINK ENC-MOV-RR
   HEAD-ROW-LBL CALL,
   RAX RAX ASM-SINK ENC-TEST-RR  C-E miss JCC,
   RDX RAX REC-CODE MOV-LOAD,
   RDX RSP 24 MOV-STORE,
   RCX RSP 16 MOV-LOAD,
   RDI RSP 0 MOV-LOAD,
   RDI RDI RCX 1 1 MEM-IDX ASM-SINK ENC-LEA
   RSI RSP 8 MOV-LOAD,
   RSI RCX ASM-SINK ENC-SUB-RR
   RSI ASM-SINK ENC-DEC
   FIND-LBL CALL,
   RAX RAX ASM-SINK ENC-TEST-RR  C-NE result JCC,
   RDX RSP 24 MOV-LOAD,
   RCX DATA-REG PKG-PUB-CELL MOV-LOAD,
   RDX RCX ASM-SINK ENC-CMP-RR  C-NE miss JCC,
   RCX RSP 16 MOV-LOAD,
   RDI RSP 0 MOV-LOAD,
   RDI RDI RCX 1 1 MEM-IDX ASM-SINK ENC-LEA
   RSI RSP 8 MOV-LOAD,
   RSI RCX ASM-SINK ENC-SUB-RR
   RSI ASM-SINK ENC-DEC
   RDX BOOT:GLOBAL-WL-CELL CELL@,  FIND-LBL CALL,
   result JMP,
   bare X64CODE:LBL,
   RDI RSP 0 MOV-LOAD,  RSI RSP 8 MOV-LOAD,
   RDX DATA-REG PKG-PRI-CELL MOV-LOAD,
   RDX RDX ASM-SINK ENC-TEST-RR  C-E pub JCC,
   FIND-LBL CALL,
   RAX RAX ASM-SINK ENC-TEST-RR  C-NE result JCC,
   pub X64CODE:LBL,
   RDX DATA-REG PKG-PUB-CELL MOV-LOAD,
   RDX RDX ASM-SINK ENC-TEST-RR  C-E enclosing-pri JCC,
   FIND-LBL CALL,
   RAX RAX ASM-SINK ENC-TEST-RR  C-NE result JCC,
   enclosing-pri X64CODE:LBL,
   RDX DATA-REG ENCLOSING:PRI MOV-LOAD,
   RDX RDX ASM-SINK ENC-TEST-RR  C-E enclosing-pub JCC,
   FIND-LBL CALL,
   RAX RAX ASM-SINK ENC-TEST-RR  C-NE result JCC,
   enclosing-pub X64CODE:LBL,
   RDX DATA-REG ENCLOSING:PUB MOV-LOAD,
   RDX RDX ASM-SINK ENC-TEST-RR  C-E global JCC,
   FIND-LBL CALL,
   RAX RAX ASM-SINK ENC-TEST-RR  C-NE result JCC,
   global X64CODE:LBL,
   RDX BOOT:GLOBAL-WL-CELL CELL@,  FIND-LBL CALL,
   result X64CODE:LBL,
   RAX RAX ASM-SINK ENC-TEST-RR  C-E miss JCC,
   RAX RAX REC-FLAGS MOV-LOAD,
   RAX 59 >IMM8 ASM-SINK ENC-SHR-RI8
   RAX 2 >IMM8 ASM-SINK ENC-AND-RI8
   done JMP,
   miss X64CODE:LBL,
   RAX ZERO-REG,
   done X64CODE:LBL,
   RAX PUSH,
   RSP 32 >IMM8 ASM-SINK ENC-ADD-RI8 ;

\ The interpreter installs these entries in the linked DATA image.
: CELL-JUMP, ( n -- )
   RAX DATA-REG rot MOV-LOAD,
   RAX JMP-REG, ;

\ The guard runs inside a frame record, which closes just before the jump, so
\ the return address is at [rsp] on the jump.
: PROVIDED, ( n -- )
   RECORD-OPEN,  ROW$ TASK-GUARD,
   RAX DATA-REG rot MOV-LOAD,  RECORD-CLOSE,  RAX JMP-REG, ;

\ The crash handler may resume a thread past the opening, so its length is
\ X64BOOT:ENTRY-OPEN-BYTES.
: ENTRY-OPEN, ( -- )
   X64CODE:ASM-LEN  RECORD-OPEN,  X64CODE:ASM-LEN swap -
   X64BOOT:ENTRY-OPEN-BYTES <> if
      s" x64kernel: a throw entry's record opening is not ENTRY-OPEN-BYTES long"
      EXIT-STATUS:INTERNAL die
   then ;

\ An access below the data stack faults before touching a cell. Empty the
\ stack before throwing; a catch restores its own cursor. The crash handler
\ resumes a faulting thread at the fault entry with the code in rax. At
\ either, the crash handler has left a return into the faulting code at
\ [rsp], as a call leaves one, so each opens a frame record.
: THROW-ENTRIES, ( -- )
   X64BOOT:LFAULTREC @ >LABEL X64CODE:LBL {: fault:label end:label :}
   s" (FLOORREC)" FLOORREC-LBL LABEL>N fault LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   s" (LFAULTREC)" fault LABEL>N end LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   FLOORREC-LBL X64CODE:LBL,  ENTRY-OPEN,
   DSP DATA-REG STACK-ABI:BASE-CELL MOV-LOAD,
   RAX -9851 IMM64,  THROW,                      \ E-UNDERFLOW
   fault X64CODE:LBL,  ENTRY-OPEN,  THROW,
   end X64CODE:LBL,
   THROW-SWITCH, ;

public

: CONTROL, ( -- )
   FLOORREC-PENDING @ if
      false FLOORREC-PENDING !
   else
      X64CODE:LBL FLOORREC-ENTRY !
   then
   THROW-ENTRIES,
   s" execute" [: RAX POP,  0 INVOKE, ;] FPRIM
   s" execute-floor" [: EXECUTE-FLOOR, ;] FPRIM
   s" 2>r" [: 2>R, ;] PRIM
   s" 2r>" [: 2R>, ;] PRIM
   s" 2r@" [: 2R@, ;] PRIM
   s" catch" [: CAUGHT,  RAX PUSH, ;] FPRIM
   s" throw" [: RAX POP,  NONZERO-CODE,  PLACED-THROW, ;] FPRIM
   s" halt-throw" [: RAX POP,  THROW, ;] FPRIM
   s" finally" [: FINALLY, ;] FPRIM
   s" c2-invoke" [: C2-INVOKE, ;] FPRIM
   s" c2-init-stow" [: C2-INIT-STOW, ;] FPRIM
   s" c2-records-stow" [: C2-RECORDS-STOW, ;] FPRIM
   s" die" [: DIE, ;] FPRIM
   s" die-closed" [: DIE-CLOSED, ;] FPRIM
   CLOSED-ARMS,
   s" source-file-run" [: false CLOSED-CALL, ;] PRIM
   s" evaluate" [: PROVIDED-XT:EVALUATE-CELL PROVIDED, ;] PRIM
   s" evaluate-closed" [: true CLOSED-CALL, ;] PRIM
   s" evaluate-range" [: PROVIDED-XT:EVALUATE-RANGE-CELL PROVIDED, ;]
      PRIM
   s" literal" [: PROVIDED-XT:LITERAL-CELL PROVIDED, ;] PRIM
   s" compile," [: PROVIDED-XT:COMPILE-CELL PROVIDED, ;] PRIM
   s" ;" [: PROVIDED-XT:END-CELL PROVIDED, ;] PRIM
   s" policy-admit" [: PROVIDED-XT:POLICY-ADMIT-CELL CELL-JUMP, ;] PRIM
   s" policy-seal" [: PROVIDED-XT:POLICY-SEAL-CELL CELL-JUMP, ;] PRIM
   s" create" [: CREATE-BODY ;] FPRIM
   s" parse-name" [: PARSE-NAME-BODY ;] PRIM
   s" bare-tok-imm?" [: TOK-IMM-BODY ;] FPRIM
   s" bare-scope-find" [: SCOPE-FIND-BODY ;] FPRIM
   s" scope-kind?" [: RAX POP,  SCOPE-KIND-LBL CALL,  RAX PUSH, ;] FPRIM ;

private

\ The twins of habu1.f BATFETCH .. BFENCE. x86-64 orders memory as total store
\ order: a plain load already has LDAR's acquire order, but a plain store may
\ pass a later load, which STLR followed by LDAR forbids, so the store is the
\ implicitly locked xchg.

: ATOMIC-FETCH, ( -- )
   0 X64RT:G-POP
   RAX RAX MEM-AT ASM-SINK ENC-MOV-RM
   0 X64RT:G-PUSH ;

: ATOMIC-STORE, ( -- )
   1 X64RT:G-POP  0 X64RT:G-POP
   RAX RCX MEM-AT ASM-SINK ENC-XCHG-MR ;

\ A 32-bit load zero-extends.
: ATOMIC-U32-FETCH, ( -- )
   0 X64RT:G-POP
   0 >R32 RAX MEM-AT ASM-SINK ENC-MOV32-RM
   0 X64RT:G-PUSH ;

: ATOMIC-U32-STORE, ( -- )
   1 X64RT:G-POP  0 X64RT:G-POP
   0 >R32 RCX MEM-AT ASM-SINK ENC-XCHG32-MR ;

\ atomic-add ( n ^n -- n ), answering the value the cell held.
: ATOMIC-ADD, ( -- )
   1 X64RT:G-POP  0 X64RT:G-POP
   RAX RCX MEM-AT ASM-SINK ENC-LOCK-XADD-MR
   0 X64RT:G-PUSH ;

\ atomic-cas ( a a ^a -- a ): the expected value in rax and the new one in
\ rdx. It answers the value the cell held, which cmpxchg leaves in rax whether
\ or not it matched.
: ATOMIC-CAS, ( -- )
   1 X64RT:G-POP  2 X64RT:G-POP  0 X64RT:G-POP
   RDX RCX MEM-AT ASM-SINK ENC-LOCK-CMPXCHG-MR
   0 X64RT:G-PUSH ;

public

: ATOMICS, ( -- )
   s" atomic@" [: ATOMIC-FETCH, ;] PRIM
   s" atomic!" [: ATOMIC-STORE, ;] PRIM
   s" atomic-u32@" [: ATOMIC-U32-FETCH, ;] PRIM
   s" atomic-u32!" [: ATOMIC-U32-STORE, ;] PRIM
   s" atomic-add" [: ATOMIC-ADD, ;] PRIM
   s" atomic-cas" [: ATOMIC-CAS, ;] PRIM
   s" fence" [: ASM-SINK ENC-MFENCE ;] PRIM ;

\ x86-64 code spans end on any byte.
\ Writes at CP pad to a CODE-SLOT: int3 after code, zeros after a record's name.

private

$CC constant INT3                      \ the byte code-publish fills a slot's gap with

\ The trap's label, made by PUBLICATION, in the stream it emits it into.
variable SEAL-TRAP-CELL
: SEAL-TRAP-LBL ( -- label ) SEAL-TRAP-CELL @ >LABEL ;

\ Where a rejection goes that the ARM64 kernel has no check for: it prints
\ nothing.
: SEAL-TRAP, ( -- )
   SEAL-TRAP-LBL X64CODE:LBL,  EXIT-STATUS:SEAL-VIOLATION EXIT-GROUP, ;

\ With the seal set, branch when rdx names an OWNER-API wordlist, the
\ protected ones.
: OPEN-WID, ( label -- ) {: prot:label :}
   X64CODE:LBL {: open:label :}
   RAX DATA-REG SEAL-NDICT-CELL MOV-LOAD,
   RAX RAX ASM-SINK ENC-TEST-RR  C-E open JCC,
   RDX OWNER-API-PUB-WID >IMM8 ASM-SINK ENC-CMP-RI8  C-E prot JCC,
   RDX OWNER-API-PRI-WID >IMM8 ASM-SINK ENC-CMP-RI8  C-E prot JCC,
   open X64CODE:LBL, ;

\ patch32 ( n n -- ): write through the alias of the RX target.
: PATCH32, ( -- )
   R8 POP,  R9 POP,                                    \ the address, the word
   R8 WRITE-ALIAS,
   R9 R64>N >R32 R8 MEM-AT ASM-SINK ENC-MOV32-MR
   ASM-SINK ENC-CODE-SYNC ;

: SLOT-UP, ( r64 r64 -- ) {: dst:r64 src:r64 :}
   dst src CODE-SLOT 1- MEM-OFF ASM-SINK ENC-LEA
   dst CODE-SLOT negate >IMM8 ASM-SINK ENC-AND-RI8 ;

\ Branch to the label unless a whole cell fits between rax and rcx; r9 = rax + CELL.
: CELL-FITS, ( label -- ) {: tail:label :}
   X64ASM:R9 X64ASM:RAX CELL X64ASM:MEM-OFF X64CODE:ASM-SINK X64ASM:ENC-LEA
   X64ASM:R9 X64ASM:RCX X64CODE:ASM-SINK X64ASM:ENC-CMP-RR  X64ASM:C-A tail X64CODE:JCC, ;

\ code-publish's frame: the source, the destination, the length and the slot
\ past the span.
0 constant PUB-SRC
8 constant PUB-DST
16 constant PUB-LEN
24 constant PUB-SLOT
32 constant PUB-FRAME

\ code-publish ( ^u8 n n -- ): the twin of BCODEPUBLISH. The span is nonzero,
\ does not wrap and lies in [CODE:START, CODE:END), and dst is CP: a
\ publication is an append. int3 fills [dst+len, slot). Without sync it is
\ code-place, which leaves the serializing to code-flush. A dst other than CP
\ goes to away.
: PUBLISH, ( label bool -- ) {: away:label sync:bool :}
   ENGINE-GPR:X64-CP >R64 {: cp:r64 :}
   X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL {: copy:label copied:label fill:label filled:label :}
   X64CODE:LBL X64CODE:LBL {: copy-tail:label fill-tail:label :}
   X64ASM:RSI POP,  X64ASM:RDI POP,  X64ASM:RDX POP,                        \ len, dst, src
   X64ASM:RDI cp X64CODE:ASM-SINK X64ASM:ENC-CMP-RR  X64ASM:C-NE away X64CODE:JCC,     \ not an append at CP
   X64ASM:RSI X64ASM:RSI X64CODE:ASM-SINK X64ASM:ENC-TEST-RR  X64ASM:C-E SEAL-TRAP-LBL CALL-IF,    \ a window of nothing
   X64ASM:RAX X64ASM:RDI X64ASM:RSI 1 0 X64ASM:MEM-IDX X64CODE:ASM-SINK X64ASM:ENC-LEA            \ rax = the span's end
   X64ASM:RAX X64ASM:RDI X64CODE:ASM-SINK X64ASM:ENC-CMP-RR  X64ASM:C-B SEAL-TRAP-LBL CALL-IF,     \ an unsigned wrap
   X64ASM:RCX SHARED-DATA,
   X64ASM:RDI X64ASM:RCX START-CELL X64ASM:MEM-OFF X64CODE:ASM-SINK X64ASM:ENC-CMP-RM  X64ASM:C-B SEAL-TRAP-LBL CALL-IF,  \ below the code area
   X64ASM:RAX X64ASM:RCX END-CELL X64ASM:MEM-OFF X64CODE:ASM-SINK X64ASM:ENC-CMP-RM  X64ASM:C-A SEAL-TRAP-LBL CALL-IF,    \ past it
   X64ASM:RSP PUB-FRAME X64ASM:>IMM8 X64CODE:ASM-SINK X64ASM:ENC-SUB-RI8
   X64ASM:RDX X64ASM:RSP PUB-SRC MOV-STORE,  X64ASM:RDI X64ASM:RSP PUB-DST MOV-STORE,  X64ASM:RSI X64ASM:RSP PUB-LEN MOV-STORE,
   X64ASM:RDI X64ASM:RAX SLOT-UP,  X64ASM:RDI X64ASM:RSP PUB-SLOT MOV-STORE,
   X64ASM:RDX X64ASM:RSP PUB-SRC MOV-LOAD,  X64ASM:RDI X64ASM:RSP PUB-DST MOV-LOAD,  X64ASM:RCX X64ASM:RSP PUB-LEN MOV-LOAD,
   X64ASM:RDI WRITE-ALIAS,
   X64ASM:RAX ZERO-REG,
   copy X64CODE:LBL,
   copy-tail CELL-FITS,
   X64ASM:R8 X64ASM:RDX X64ASM:RAX 1 0 X64ASM:MEM-IDX X64CODE:ASM-SINK X64ASM:ENC-MOV-RM
   X64ASM:R8 X64ASM:RDI X64ASM:RAX 1 0 X64ASM:MEM-IDX X64CODE:ASM-SINK X64ASM:ENC-MOV-MR
   X64ASM:RAX X64ASM:R9 X64CODE:ASM-SINK X64ASM:ENC-MOV-RR
   copy X64CODE:JMP,
   copy-tail X64CODE:LBL,
   X64ASM:RAX X64ASM:RCX X64CODE:ASM-SINK X64ASM:ENC-CMP-RR  X64ASM:C-AE copied X64CODE:JCC,
   X64ASM:R8 X64ASM:RDX X64ASM:RAX 1 0 X64ASM:MEM-IDX X64CODE:ASM-SINK X64ASM:ENC-MOVZX-8-RM
   8 X64ASM:>R8 X64ASM:RDI X64ASM:RAX 1 0 X64ASM:MEM-IDX X64CODE:ASM-SINK X64ASM:ENC-MOV8-MR
   X64ASM:RAX X64CODE:ASM-SINK X64ASM:ENC-INC
   copy-tail X64CODE:JMP,
   copied X64CODE:LBL,
   X64ASM:RCX X64ASM:RSP PUB-SLOT MOV-LOAD,
   X64ASM:RCX X64ASM:RSP PUB-DST X64ASM:MEM-OFF X64CODE:ASM-SINK X64ASM:ENC-SUB-RM          \ rcx = slot - RX dst
   X64ASM:R8 INT3 $0101010101010101 * IMM64,                   \ int3 in every byte
   fill X64CODE:LBL,                                           \ int3 to the slot
   fill-tail CELL-FITS,
   X64ASM:R8 X64ASM:RDI X64ASM:RAX 1 0 X64ASM:MEM-IDX X64CODE:ASM-SINK X64ASM:ENC-MOV-MR
   X64ASM:RAX X64ASM:R9 X64CODE:ASM-SINK X64ASM:ENC-MOV-RR
   fill X64CODE:JMP,
   fill-tail X64CODE:LBL,
   X64ASM:RAX X64ASM:RCX X64CODE:ASM-SINK X64ASM:ENC-CMP-RR  X64ASM:C-AE filled X64CODE:JCC,
   8 X64ASM:>R8 X64ASM:RDI X64ASM:RAX 1 0 X64ASM:MEM-IDX X64CODE:ASM-SINK X64ASM:ENC-MOV8-MR
   X64ASM:RAX X64CODE:ASM-SINK X64ASM:ENC-INC
   fill-tail X64CODE:JMP,
   filled X64CODE:LBL,
   sync if ASM-SINK ENC-CODE-SYNC then
   cp RSP PUB-SLOT MOV-LOAD,                           \ the slot is claimed
   RSP PUB-FRAME >IMM8 ASM-SINK ENC-ADD-RI8 ;

\ Clobbers rcx.
: DICT-CHANGED, ( -- )
   RCX DICT-CHANGES-CELL CELL@,  RCX ASM-SINK ENC-INC  RCX DICT-CHANGES-CELL CELL!, ;

\ RAX is the new published count. Keep all caller scratch registers intact.
\ The first mapped cell is the last number issued; slot cells follow it.
: OCC-COUNT, ( -- )
   X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL
   {: lower:label up:label up-done:label down:label done:label :}
   X64CODE:LBL {: hw:label :}
   RAX ASM-SINK ENC-PUSH  RCX ASM-SINK ENC-PUSH  RDX ASM-SINK ENC-PUSH
   R8 ASM-SINK ENC-PUSH  R9 ASM-SINK ENC-PUSH
   R10 ASM-SINK ENC-PUSH  R11 ASM-SINK ENC-PUSH
   RDX DEF-OCC:PTR-CELL CELL@,
   RAX NDICT-REG ASM-SINK ENC-CMP-RR
   C-B lower JCC,  C-E done JCC,
   R8 RDX MEM-AT ASM-SINK ENC-MOV-RM
   RCX NDICT-REG ASM-SINK ENC-MOV-RR
   up X64CODE:LBL,
      RCX RAX ASM-SINK ENC-CMP-RR  C-AE up-done JCC,
      R8 ASM-SINK ENC-INC
      R8 RDX RCX CELL CELL MEM-IDX ASM-SINK ENC-MOV-MR
      RCX ASM-SINK ENC-INC  up JMP,
   up-done X64CODE:LBL,
      R8 RDX MEM-AT ASM-SINK ENC-MOV-MR
      done JMP,
   lower X64CODE:LBL,
      REWIND-NDICT-LBL CALL,
      R9 NDICT-HW-CELL CELL@,                     \ raise the high-water to the count this lowers from
      R9 NDICT-REG ASM-SINK ENC-CMP-RR  C-AE hw JCC,   \ (layout.f NDICT-HW-CELL)
      NDICT-REG NDICT-HW-CELL CELL!,
   hw X64CODE:LBL,
      DICT-CHANGED,
      RCX RAX ASM-SINK ENC-MOV-RR
      R11 ZERO-REG,
   down X64CODE:LBL,
      RCX NDICT-REG ASM-SINK ENC-CMP-RR  C-AE done JCC,
      R11 RDX RCX CELL CELL MEM-IDX ASM-SINK ENC-MOV-MR
      RCX ASM-SINK ENC-INC  down JMP,
   done X64CODE:LBL,
   NDICT-REG RAX ASM-SINK ENC-MOV-RR
   R11 ASM-SINK ENC-POP  R10 ASM-SINK ENC-POP
   R9 ASM-SINK ENC-POP  R8 ASM-SINK ENC-POP
   RDX ASM-SINK ENC-POP  RCX ASM-SINK ENC-POP  RAX ASM-SINK ENC-POP ;

: RECORD-AT, ( r64 -- ) {: idx:r64 :}
   R8 idx DREC >IMM8 ASM-SINK ENC-IMUL-RRI8
   R8 DBASE-AT ASM-SINK ENC-ADD-RM ;

\ xref-retarget ( n n n -- ): the twin of BXREFRETARGET. The index names a live
\ record or the pending one, NDICT, and none past it; a length of 0 or above
\ CODE-SPAN:MAX is rejected. The length, the cell after the code
\ cell, is stored first and the address last: under total store order a plain
\ store publishes after the one before it, where ARM64 needs STLR.
: RETARGET, ( label label -- ) {: index:label len:label :}
   X64CODE:LBL X64CODE:LBL {: pending:label done:label :}
   RCX POP,  R9 POP,  R10 POP,                         \ the index, the length, the start
   RCX NDICT-REG ASM-SINK ENC-CMP-RR  C-A index JCC,
   RAX CODE-SPAN:MAX IMM32,
   R9 RAX ASM-SINK ENC-CMP-RR  C-A len JCC,
   R9 R9 ASM-SINK ENC-TEST-RR  C-E len JCC,
   RSP 16 >IMM8 ASM-SINK ENC-SUB-RI8
   RAX ZERO-REG,  RAX RSP 0 MEM-OFF ASM-SINK ENC-MOV-MR
   RCX NDICT-REG ASM-SINK ENC-CMP-RR  C-E pending JCC,
   R11 DATA-REG DEF-OCC:PTR-CELL MEM-OFF ASM-SINK ENC-MOV-RM
   RDX R11 RCX CELL CELL MEM-IDX ASM-SINK ENC-LEA
   RDX RSP 0 MEM-OFF ASM-SINK ENC-MOV-MR
   R11 RSP CELL MEM-OFF ASM-SINK ENC-MOV-MR
   RAX ZERO-REG,  RAX RDX MEM-AT ASM-SINK ENC-MOV-MR
   pending X64CODE:LBL,
   RCX RECORD-AT,
   R9 R8 REC-CODE CELL + MOV-STORE,
   R10 R8 REC-CODE MOV-STORE,
   RDX RSP 0 MEM-OFF ASM-SINK ENC-MOV-RM
   RDX RDX ASM-SINK ENC-TEST-RR  C-E done JCC,
   R11 RSP CELL MEM-OFF ASM-SINK ENC-MOV-RM
   RAX R11 MEM-AT ASM-SINK ENC-MOV-RM  RAX ASM-SINK ENC-INC
   RAX R11 MEM-AT ASM-SINK ENC-MOV-MR
   RAX RDX MEM-AT ASM-SINK ENC-MOV-MR
   done X64CODE:LBL,
   RSP 16 >IMM8 ASM-SINK ENC-ADD-RI8 ;

\ Copy rcx bytes from rsi to rdi, stepping both past them. Clobbers rax.
: COPY-BYTES, ( -- )
   X64CODE:LBL X64CODE:LBL {: next:label done:label :}
   next X64CODE:LBL,
   RCX RCX ASM-SINK ENC-TEST-RR  C-E done JCC,
   RAX RSI MEM-AT ASM-SINK ENC-MOVZX-8-RM
   0 >R8 RDI MEM-AT ASM-SINK ENC-MOV8-MR
   RSI ASM-SINK ENC-INC  RDI ASM-SINK ENC-INC  RCX ASM-SINK ENC-DEC
   next JMP,
   done X64CODE:LBL, ;

\ Store rcx zero bytes from rdi, stepping it past them. Clobbers rax.
: ZERO-BYTES, ( -- )
   X64CODE:LBL X64CODE:LBL {: next:label done:label :}
   RAX ZERO-REG,
   next X64CODE:LBL,
   RCX RCX ASM-SINK ENC-TEST-RR  C-E done JCC,
   0 >R8 RDI MEM-AT ASM-SINK ENC-MOV8-MR
   RDI ASM-SINK ENC-INC  RCX ASM-SINK ENC-DEC
   next JMP,
   done X64CODE:LBL, ;

\ does-record's frame.
0 constant DR-ENTRY                    \ the clause's entry
8 constant DR-LEN                      \ its recorded length
16 constant DR-NAME-LEN                \ its name's length
24 constant DR-NAME                    \ the parent's name bytes
32 constant DR-PAD                     \ the name's bytes at CP, CODE-SLOT whole
48 constant DR-FRAME

\ Store the suffix's bytes at rdi and step past them.
: SUFFIX, ( -- )
   DOES-CLAUSE:SUFFIX$ {: sfx:str :}
   sfx STR:LEN {: u:n :}
   u 0 ?do
      X64ASM:RAX sfx STR:DATA i + c@ IMM32,
      0 X64ASM:>R8 X64ASM:RDI i X64ASM:MEM-OFF X64CODE:ASM-SINK X64ASM:ENC-MOV8-MR
   loop
   RDI u >IMM8 ASM-SINK ENC-ADD-RI8 ;

\ does-record ( n n -- ): the twin of DOES-REC:NATIVE-PRIM. The parent is the
\ record PEND-CELL points at, and its clause takes the slot past the pending
\ one, NDICT+1: the entry and length given, the parent's name and ";does" out of
\ line at CP, zero-padded to a CODE-SLOT multiple, and the parent's wid.
: DOES-RECORD, ( -- )
   ENGINE-GPR:X64-CP X64ASM:>R64 {: cp:X64ASM:r64 :}
   X64ASM:RSP DR-FRAME X64ASM:>IMM8 X64CODE:ASM-SINK X64ASM:ENC-SUB-RI8
   X64ASM:RAX POP,  X64ASM:RAX X64ASM:RSP DR-LEN MOV-STORE,
   X64ASM:RAX POP,  X64ASM:RAX X64ASM:RSP DR-ENTRY MOV-STORE,
   X64ASM:R11 DATA-REG PEND-CELL MOV-LOAD,                    \ the parent's record
   X64ASM:R11 X64ASM:RCX X64ASM:RAX NAME-LEN,
   X64ASM:R11 X64ASM:RDX X64ASM:RAX NAME-AT,
   X64ASM:RCX DOES-CLAUSE:SUFFIX$ STR:LEN X64ASM:>IMM8 X64CODE:ASM-SINK X64ASM:ENC-ADD-RI8
   X64ASM:RCX X64ASM:RSP DR-NAME-LEN MOV-STORE,
   X64ASM:RDX X64ASM:RSP DR-NAME MOV-STORE,
   X64ASM:RAX X64ASM:RCX SLOT-UP,
   X64ASM:RAX X64ASM:RSP DR-PAD MOV-STORE,
   X64ASM:RSI X64ASM:RSP DR-NAME MOV-LOAD,
   X64ASM:RDI cp X64CODE:ASM-SINK X64ASM:ENC-MOV-RR  X64ASM:RDI WRITE-ALIAS,
   X64ASM:RCX X64ASM:RSP DR-NAME-LEN MOV-LOAD,  X64ASM:RCX DOES-CLAUSE:SUFFIX$ STR:LEN X64ASM:>IMM8 X64CODE:ASM-SINK X64ASM:ENC-SUB-RI8
   COPY-BYTES,                                         \ the parent's name
   SUFFIX,
   RCX RSP DR-PAD MOV-LOAD,
   RCX RSP DR-NAME-LEN MEM-OFF ASM-SINK ENC-SUB-RM
   ZERO-BYTES,                                         \ the zeros to the pad
   RDI NDICT-REG 1 MEM-OFF ASM-SINK ENC-LEA
   RDI RECORD-AT,
   RDI R8 ASM-SINK ENC-MOV-RR
   RAX RSP DR-ENTRY MOV-LOAD,  RAX RDI REC-CODE MOV-STORE,
   RAX RSP DR-LEN MOV-LOAD,  RAX RDI REC-CODE CELL + MOV-STORE,
   RAX DNAME-EXT IMM64,
   RAX RSP DR-NAME-LEN MEM-OFF ASM-SINK ENC-OR-RM
   RAX RDI REC-FLAGS MOV-STORE,
   cp RDI REC-NAME MOV-STORE,
   RAX ZERO-REG,  RAX RDI REC-NAME CELL + MOV-STORE,
   RAX DATA-REG PEND-CELL MOV-LOAD,
   RAX RAX REC-WID MOV-LOAD,  RAX RDI REC-WID MOV-STORE,
   cp RSP DR-PAD MEM-OFF ASM-SINK ENC-ADD-RM
   RAX 1 IMM64,  RAX CLAUSE-CELL CELL!,                \ an imported definer had no `does>`
   RSP DR-FRAME >IMM8 ASM-SINK ENC-ADD-RI8 ;

: PUBLISH-ROW ( str bool -- )
   X64CODE:LBL {: name:str sync:bool away:label :}
   name
   [: away sync PUBLISH, ;]
   [: away X64CODE:LBL,  FAULT-RECORD:CODE-DEST-BAD$
      EXIT-STATUS:SEAL-VIOLATION RDI X64CRASH:DIE-LINE-VALUE-LEAVE, ;]
   FPRIM-PAST ;

: RETARGET-ROW ( -- )
   X64CODE:LBL X64CODE:LBL {: index:label len:label :}
   s" xref-retarget"
   [: index len RETARGET, ;]
   [: index X64CODE:LBL,  FAULT-RECORD:RETARGET-INDEX-BAD$
      EXIT-STATUS:SEAL-VIOLATION RCX X64CRASH:DIE-LINE-VALUE-LEAVE,
      len X64CODE:LBL,  FAULT-RECORD:RETARGET-LEN-BAD$
      EXIT-STATUS:SEAL-VIOLATION R9 X64CRASH:DIE-LINE-VALUE-LEAVE, ;]
   FPRIM-PAST ;

public

: PUBLICATION, ( -- )
   X64CODE:LBL {: trap-end:label :}
   X64CODE:LBL SEAL-TRAP-CELL !
   SEAL-TRAP,
   trap-end X64CODE:LBL,
   s" (X64-SEAL-TRAP)" SEAL-TRAP-LBL LABEL>N trap-end LABEL>N
      ENGINE-PRIMS:HELPER-REGISTER
   s" patch32" [: PATCH32, ;] FPRIM
   s" code-publish" true PUBLISH-ROW
   s" code-place" false PUBLISH-ROW
   s" code-flush" [: DSP 2 CELL * >IMM8 ASM-SINK ENC-SUB-RI8  ASM-SINK ENC-CODE-SYNC ;] FPRIM
   RETARGET-ROW
   s" does-record" [: DOES-RECORD, ;] FPRIM ;

private

: FIND-ARGS, ( -- )
   RDX R64>N X64RT:G-POP  RSI R64>N X64RT:G-POP  RDI R64>N X64RT:G-POP ;

\ `bare-search-wl ( ^u8 n n -- n )`, the twin of habu1.f BSWL: the code cell
\ of the name's record in one wordlist, or 0. An engine helper's wid
\ (OWNER-API-PRI-WID) is rejected before the search and a DNAME-INT record
\ answers 0, so `search-wl execute` never reaches an internal word.
: SEARCH-WL-BODY ( -- )
   X64CODE:LBL X64CODE:LBL {: none:label push:label :}
   FIND-ARGS,
   RDX OWNER-API-PRI-WID >IMM8 ASM-SINK ENC-CMP-RI8  C-E none JCC,
   FIND-LBL CALL,
   RAX RAX ASM-SINK ENC-TEST-RR  C-E push JCC,
   RCX DNAME-INT IMM64,
   RCX RAX REC-FLAGS MEM-OFF ASM-SINK ENC-TEST-MR  C-NE none JCC,
   RAX RAX REC-CODE MEM-OFF ASM-SINK ENC-MOV-RM
   push JMP,
   none X64CODE:LBL,
   RAX ZERO-REG,
   push X64CODE:LBL,
   RAX R64>N X64RT:G-PUSH ;

\ `xref-search-wl ( ^u8 n n -- nullable<n> )`: the record, or 0 for none, with
\ neither rejection; its row keeps it private to CHECKER-RESOLVE.
: XREF-SEARCH-WL-BODY ( -- )
   FIND-ARGS,
   FIND-LBL CALL,
   RAX R64>N X64RT:G-PUSH ;

public

: DICT-SEARCH, ( -- )
   s" bare-search-wl" [: SEARCH-WL-BODY ;] FPRIM
   s" xref-search-wl" [: XREF-SEARCH-WL-BODY ;] FPRIM ;

private

\ The linker moves the heap bounds with DP into its build space.
\ Reject rdi outside those bounds, keeping it for the diagnostic.
: DP-CHECK, ( -- )
   RAX BOOT:DP-FLOOR-CELL CELL@,
   RDI RAX ASM-SINK ENC-CMP-RR  C-L DPBAD-LBL CALL-IF,
   RAX BOOT:DP-CEILING-CELL CELL@,
   RDI RAX ASM-SINK ENC-CMP-RR  C-G DPBAD-LBL CALL-IF, ;

\ rax = the target checker's operation at offset n of its record; with no
\ record or no operation it branches to the label.
: DECL-TARGET, ( n label -- ) {: off:n absent:label :}
   RAX NCOMP-DISPATCH:TARGET-DECL-CELL CELL@,
   RAX RAX ASM-SINK ENC-TEST-RR  C-E absent JCC,
   RAX RAX off MEM-OFF ASM-SINK ENC-MOV-RM
   RAX RAX ASM-SINK ENC-TEST-RR  C-E absent JCC, ;

\ `allot ( n -- )`, the twin of habu1.f BALLOT: a positive count zeroes the
\ part of [old DP, new DP) below the release high-water (layout.f DPHW-CELL),
\ the space a lowered DP gave back, and leaves the fresh pages above it
\ untouched. A negative count hands the new DP's DATA offset to the target
\ checker's DP-CUT, ends the `,` run and raises the high-water to the old
\ DP instead. The checker call keeps no scratch register: rdi waits on the
\ machine stack, below the row's frame record, and the old
\ DP is read again from its cell.
: ALLOT-BODY ( -- )
   X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL
   {: grow:label zero:label done:label no-owner:label :}
   s" allot" TASK-GUARD,  RCX POP,  RDX DP-CELL CELL@,          \ rdx = old DP
   RDI RDX ASM-SINK ENC-MOV-RR  RDI RCX ASM-SINK ENC-ADD-RR  DP-CHECK,
   RCX RCX ASM-SINK ENC-TEST-RR  C-GE grow JCC,
   RDI ASM-SINK ENC-PUSH  RDI ASM-SINK ENC-PUSH
   CHECKER-OWNER-ABI:DP-CUT-OFF no-owner DECL-TARGET,
   RCX RDI ASM-SINK ENC-MOV-RR  RCX DATA-REG ASM-SINK ENC-SUB-RR  RCX PUSH,
   RAX ASM-SINK ENC-CALL-REG
   no-owner X64CODE:LBL,
   RDI ASM-SINK ENC-POP  RDI ASM-SINK ENC-POP
   RAX ZERO-REG,  RAX COMMA-RUN-CELL CELL!,
   RDX DP-CELL CELL@,  RDX DATA-REG ASM-SINK ENC-SUB-RR  RAX DPHW-CELL CELL@,
   RAX RDX ASM-SINK ENC-CMP-RR  C-B RAX RDX ASM-SINK ENC-CMOVCC
   RAX DPHW-CELL CELL!,  done JMP,
   grow X64CODE:LBL,
   X64BOOT:ALLOT-COMMIT,
   RAX DPHW-CELL CELL@,  RAX DATA-REG ASM-SINK ENC-ADD-RR
   RAX RDI ASM-SINK ENC-CMP-RR  C-A RAX RDI ASM-SINK ENC-CMOVCC   \ rax = min(high-water, new DP)
   RCX ZERO-REG,
   zero X64CODE:LBL,
   RDX RAX ASM-SINK ENC-CMP-RR  C-AE done JCC,
   RCX R64>N >R8 RDX MEM-AT ASM-SINK ENC-MOV8-MR
   RDX ASM-SINK ENC-INC  zero JMP,
   done X64CODE:LBL,
   RDI DP-CELL CELL!, ;

\ `, ( n -- )`, the twin of habu1.f BCOMMA: it keeps the latest run of its
\ cells that starts at a created body. A cell written at the body start starts
\ a run, even where the last run ended; one written at the run's end extends it.
: COMMA-BODY ( -- )
   X64CODE:LBL X64CODE:LBL X64CODE:LBL {: more:label grow:label done:label :}
   s" ," TASK-GUARD,  RCX POP,  RDX DP-CELL CELL@,
   RDI RDX CELL MEM-OFF ASM-SINK ENC-LEA  DP-CHECK,
   RCX RDX MEM-AT ASM-SINK ENC-MOV-MR  RDI DP-CELL CELL!,
   RAX COMMA-BASE-CELL CELL@,  RAX RDX ASM-SINK ENC-CMP-RR  C-NE more JCC,
   RDX COMMA-RUN-CELL CELL!,  grow JMP,
   more X64CODE:LBL,
   RAX COMMA-END-CELL CELL@,  RAX RDX ASM-SINK ENC-CMP-RR  C-NE done JCC,
   grow X64CODE:LBL,
   RDI COMMA-END-CELL CELL!,
   done X64CODE:LBL, ;

\ The heap rows move DP, so each begins with the task-live guard, as the
\ ARM64 bodies do. `,` and c, check the DP past their store before it lands.
: HEAP, ( -- )
   s" here" [: RAX DP-CELL CELL@,  RAX PUSH, ;] PRIM
   s" allot" [: ALLOT-BODY ;] FPRIM
   s" align" [:
      s" align" TASK-GUARD,  RDI DP-CELL CELL@,
      RDI CELL 1- >IMM8 ASM-SINK ENC-ADD-RI8
      RDI CELL negate >IMM8 ASM-SINK ENC-AND-RI8
      DP-CHECK,  RDI DP-CELL CELL!, ;] FPRIM
   s" ," [: COMMA-BODY ;] FPRIM
   s" c," [:
      s" c," TASK-GUARD,  RCX POP,  RDX DP-CELL CELL@,
      RDI RDX 1 MEM-OFF ASM-SINK ENC-LEA  DP-CHECK,
      RCX R64>N >R8 RDX MEM-AT ASM-SINK ENC-MOV8-MR  RDI DP-CELL CELL!, ;] FPRIM ;

\ .s ( -- ): print each cell from the base up, one per line, and leave them.
\ The cursor lives in SSCR-CELL, as on ARM64: a device write calls an xt that
\ may clobber every scratch register.
: DOT-S-BODY ( -- )
   X64CODE:LBL X64CODE:LBL {: loop:label done:label :}
   RAX S0-CELL CELL@,  RAX SSCR-CELL CELL!,
   loop X64CODE:LBL,
   RAX SSCR-CELL CELL@,  RAX DSP ASM-SINK ENC-CMP-RR  C-AE done JCC,
   RAX RAX MEM-AT ASM-SINK ENC-MOV-RM  G-PRINT9
   RAX SSCR-CELL CELL@,  RAX CELL >IMM8 ASM-SINK ENC-ADD-RI8
   RAX SSCR-CELL CELL!,
   loop JMP,
   done X64CODE:LBL, ;

\ Every printer, f. too, writes through OUT-CELL's device and opens a frame
\ record, so a device's write finds the printer's caller on the chain.
: PRINTERS, ( -- )
   s" ." [: RAX POP,  G-PRINT9 ;] FPRIM
   s" u." [: RAX POP,  G-PRINTU9 ;] FPRIM
   s" .s" [: DOT-S-BODY ;] FPRIM
   s" depth" [:
      RAX DSP ASM-SINK ENC-MOV-RR
      RAX DATA-REG S0-CELL MEM-OFF ASM-SINK ENC-SUB-RM
      RAX 3 >IMM8 ASM-SINK ENC-SHR-RI8  RAX PUSH, ;] PRIM
   s" emit" [: RAX POP,  G-EMITC ;] FPRIM
   s" cr" [: RAX STR:LF IMM32,  G-EMITC ;] FPRIM
   s" space" [: RAX STR:SPACE IMM32,  G-EMITC ;] FPRIM
   s" type" [: RDX POP,  RSI POP,  G-OUT ;] FPRIM ;

\ Branch to the label unless rax is a live code entry, CODE:START <= rax <
\ CP, unsigned: set-check's install window. It catches a wild
\ install, not a well-formed pointer into live code. Clobbers rdx.
: WINDOW, ( label -- ) {: bad:label :}
   RDX SHARED-DATA,
   RAX RDX START-CELL MEM-OFF ASM-SINK ENC-CMP-RM  C-B bad JCC,
   RAX CP-REG ASM-SINK ENC-CMP-RR  C-AE bad JCC, ;

\ set-check ( xt -- ): the xt must lie in the window, so 0 dies too; the rule
\ is habu1.f BSETCHECK's.
: SET-CHECK-BODY ( -- )
   X64CODE:LBL X64CODE:LBL {: bad:label done:label :}
   RAX POP,
   bad WINDOW,
   RAX HOOK-CELL CELL!,
   done JMP,
   bad X64CODE:LBL,  S\" set-check: invalid checker xt\n" EXIT-STATUS:REJECTED STDERR-EXIT,
   done X64CODE:LBL, ;

\ set-preflight ( xt -- ): installs once. With the cell set, the same xt is
\ inert and any other rejected; with it empty, the xt must lie in the window.
: SET-PREFLIGHT-BODY ( -- )
   X64CODE:LBL X64CODE:LBL X64CODE:LBL {: invalid:label empty:label done:label :}
   RAX POP,
   RCX COMPILE-PREFLIGHT-CELL CELL@,
   RCX RCX ASM-SINK ENC-TEST-RR  C-E empty JCC,
   RCX RAX ASM-SINK ENC-CMP-RR  C-E done JCC,
   S\" set-preflight: invalid or replaced hook\n" EXIT-STATUS:REJECTED STDERR-EXIT,
   empty X64CODE:LBL,
   RAX RAX ASM-SINK ENC-TEST-RR  C-E invalid JCC,
   invalid WINDOW,
   RAX COMPILE-PREFLIGHT-CELL CELL!,
   done JMP,
   invalid X64CODE:LBL,  S\" set-preflight: invalid hook\n" EXIT-STATUS:REJECTED STDERR-EXIT,
   done X64CODE:LBL, ;

\ The checker's hooks live in sealed DATA cells, so a direct store from the row
\ is their only writer once the engine is sealed.
: HOOKS, ( -- )
   s" set-check" [: SET-CHECK-BODY ;] FPRIM
   s" check@" [: RAX HOOK-CELL CELL@,  RAX PUSH, ;] PRIM
   s" set-preflight" [: SET-PREFLIGHT-BODY ;] FPRIM ;

\ The twins of habu1.f BCPFETCH .. BDATAFETCH, BRBASE, BCPSET, BNDSET and
\ BNDAPPEND; a row that moves r14 keeps the index authoritative through HIDX.

\ Once a count lowers, a create record at or beyond its new end is retired.
\ The next definition may reuse that address, so does-patch must forget it.
: LASTC-TRIM, ( -- )
   X64CODE:LBL {: live:label :}
   RDX NDICT-REG DREC >IMM8 ASM-SINK ENC-IMUL-RRI8
   RDX DBASE-AT ASM-SINK ENC-ADD-RM
   RCX LASTC-CELL CELL@,
   RCX RDX ASM-SINK ENC-CMP-RR  C-B live JCC,
   RCX ZERO-REG,  RCX LASTC-CELL CELL!,
   live X64CODE:LBL, ;

\ An exact already-resolved record pointer becomes a process-local reference.
: DEF-SELECT-BODY ( -- )
   X64CODE:LBL X64CODE:LBL {: bad:label done:label :}
   RAX POP,
   RAX DBASE-AT ASM-SINK ENC-CMP-RM  C-B bad JCC,
   RAX DBASE-AT ASM-SINK ENC-SUB-RM
   RDX ZERO-REG,  RCX DREC IMM32,  RCX ASM-SINK ENC-DIV
   RDX RDX ASM-SINK ENC-TEST-RR  C-NE bad JCC,
   RAX NDICT-REG ASM-SINK ENC-CMP-RR  C-AE bad JCC,
   R8 DEF-OCC:PTR-CELL CELL@,
   R9 R8 RAX CELL CELL MEM-IDX ASM-SINK ENC-MOV-RM
   R9 R9 ASM-SINK ENC-TEST-RR  C-E bad JCC,
   RAX PUSH,  R9 PUSH,  done JMP,
   bad X64CODE:LBL,
   RAX DEF-OCC:E-SELECT IMM64,  THROW,
   done X64CODE:LBL, ;

\ Check the slot and number before touching any dictionary record byte.
: DEF-RESOLVE-BODY ( -- )
   X64CODE:LBL X64CODE:LBL {: stale:label done:label :}
   R10 POP,  RAX POP,
   R10 R10 ASM-SINK ENC-TEST-RR  C-E stale JCC,
   RAX NDICT-REG ASM-SINK ENC-CMP-RR  C-AE stale JCC,
   R8 DEF-OCC:PTR-CELL CELL@,
   R9 R8 RAX CELL CELL MEM-IDX ASM-SINK ENC-MOV-RM
   R9 R10 ASM-SINK ENC-CMP-RR  C-NE stale JCC,
   RAX RAX DREC >IMM8 ASM-SINK ENC-IMUL-RRI8
   RAX DBASE-AT ASM-SINK ENC-ADD-RM
   RAX PUSH,  done JMP,
   stale X64CODE:LBL,
   RAX DEF-OCC:E-STALE IMM64,  THROW,
   done X64CODE:LBL, ;

\ A successful code rewind retires any published span that reaches its floor.
\ Its row cp!, like ndict!, opens a frame record for the rewind hook.
: DEF-CODE-RECLAIM-BODY ( -- )
   REWIND-CP-LBL CALL,
   X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL
   {: scan:label next:label span:label done:label :}
   RCX ZERO-REG,
   scan X64CODE:LBL,
      RCX NDICT-REG ASM-SINK ENC-CMP-RR  C-AE done JCC,
      RCX RECORD-AT,
      R10 R8 REC-WID MEM-OFF ASM-SINK ENC-MOV-RM
      R10 WL:RETIRED >IMM8 ASM-SINK ENC-CMP-RI8  C-E span JCC,
      R10 R10 ASM-SINK ENC-TEST-RR  C-S next JCC,
   span X64CODE:LBL,
      R9 R8 REC-CODE MEM-OFF ASM-SINK ENC-MOV-RM
      R9 CP-REG ASM-SINK ENC-CMP-RR  C-AE next JCC,
      R10 R8 REC-CODE CELL + MEM-OFF ASM-SINK ENC-MOV-RM
      R9 R10 ASM-SINK ENC-ADD-RR
      R9 RDI ASM-SINK ENC-CMP-RR  C-BE next JCC,
      RAX DEF-OCC:PTR-CELL CELL@,
      R11 ZERO-REG,
      R11 RAX RCX CELL CELL MEM-IDX ASM-SINK ENC-MOV-MR
   next X64CODE:LBL,
      RCX ASM-SINK ENC-INC  scan JMP,
   done X64CODE:LBL, ;

\ The source owner observes newly published dictionary rows and forwards to a
\ distinct target owner during checker replacement. Older owners have no
\ callback at this appended offset.
: RECORD-PUBLISHED, ( -- )
   X64CODE:LBL {: done:label :}
   RAX NCOMP-DISPATCH:DECL-CELL CELL@,
   RAX RAX ASM-SINK ENC-TEST-RR  C-E done JCC,
   RDX RAX ASM-SINK ENC-MOV-RR
   RDX CHECKER-OWNER-ABI:HEADER-BYTES >IMM8 ASM-SINK ENC-SUB-RI8
   RCX RDX 0 MOV-LOAD,
   RDI CHECKER-OWNER-ABI:MAGIC IMM64,
   RCX RDI ASM-SINK ENC-CMP-RR  C-NE done JCC,
   RCX RDX 8 MOV-LOAD,
   RCX CHECKER-OWNER-ABI:RECORD-PUBLISHED-OFF CELL + >IMM32 ASM-SINK ENC-CMP-RI32  C-B done JCC,
   RAX RAX CHECKER-OWNER-ABI:RECORD-PUBLISHED-OFF MOV-LOAD,
   RAX RAX ASM-SINK ENC-TEST-RR  C-E done JCC,
   RDI NDICT-REG -1 MEM-OFF ASM-SINK ENC-LEA  RDI PUSH,
   RAX ASM-SINK ENC-CALL-REG
   done X64CODE:LBL, ;

\ ndict! ( n -- ): its callers lower the count only on the main thread with no
\ task live, to a count read there earlier. The index keeps the retired
\ records, whose probe skips a record at or past the count.
: NDICT-SET-BODY ( -- )
   RAX POP,
   OCC-COUNT,
   LASTC-TRIM, ;

\ ndict-append ( n -- ): count the compiler's pending record, which must
\ be record n at the count, or its does> companion one record past it while
\ a does> body is pending, and index it. Anything else exits SEAL-VIOLATION.
: NDICT-APPEND-BODY ( -- )
   X64CODE:LBL X64CODE:LBL X64CODE:LBL {: owner:label bad:label done:label :}
   s" ndict-append" TASK-GUARD,
   RAX 0 PEEK,
   RAX NDICT-REG ASM-SINK ENC-CMP-RR  C-NE bad JCC,
   RAX DICT-RECORDS >IMM32 ASM-SINK ENC-CMP-RI32  C-AE bad JCC,
   RCX NCOMP-DISPATCH:COMP-LATCH-CELL CELL@,
   RCX RCX ASM-SINK ENC-TEST-RR  C-E bad JCC,
   RDX RAX DREC >IMM8 ASM-SINK ENC-IMUL-RRI8
   RDX DBASE-AT ASM-SINK ENC-ADD-RM                    \ rdx = record n
   RCX PEND-CELL CELL@,
   RCX RCX ASM-SINK ENC-TEST-RR  C-E bad JCC,
   RCX RDX ASM-SINK ENC-CMP-RR  C-E owner JCC,
   RCX DREC >IMM8 ASM-SINK ENC-ADD-RI8
   RCX RDX ASM-SINK ENC-CMP-RR  C-NE bad JCC,
   RCX CLAUSE-CELL CELL@,
   RCX RCX ASM-SINK ENC-TEST-RR  C-E bad JCC,
   owner X64CODE:LBL,
   DROP,
   RAX NDICT-REG 1 MEM-OFF ASM-SINK ENC-LEA
   OCC-COUNT,
   HIDX-ADD,
   RECORD-PUBLISHED,
   done JMP,
   bad X64CODE:LBL,
   s" E-SEAL-VIOLATION habu: ndict-append index not NDICT and the pending native record, or no record room:"
   EXIT-STATUS:SEAL-VIOLATION RAX X64CRASH:DIE-LINE-VALUE-LEAVE,
   done X64CODE:LBL, ;

: DICT-COUNT, ( -- )
   s" cp@" [: CP-REG PUSH, ;] PRIM
   s" dbase@" [: RAX DBASE@,  RAX PUSH, ;] PRIM
   s" data-base" [: DATA-REG PUSH, ;] PRIM
   \ Linux x86-64 and Windows map 4 KiB pages.
   s" page-bytes" [: RAX 4096 IMM32,  RAX PUSH, ;] PRIM
   s" NULL-PTR" [: RAX RAX ASM-SINK ENC-XOR-RR  RAX PUSH, ;] PRIM
   s" rbase" [: RAX RBASE-CELL CELL@,  RAX PUSH, ;] PRIM
   s" ndict@" [: NDICT-REG PUSH, ;] PRIM
   s" cp!" [:
      RCX POP,
      RDI RCX ASM-SINK ENC-MOV-RR
      DEF-CODE-RECLAIM-BODY
      CP-REG RDI ASM-SINK ENC-MOV-RR ;] FPRIM
   s" ndict!" [: NDICT-SET-BODY ;] FPRIM
   s" ndict-append" [: NDICT-APPEND-BODY ;] FPRIM
   s" def-occ-select" [: DEF-SELECT-BODY ;] FPRIM
   s" def-occ-resolve" [: DEF-RESOLVE-BODY ;] FPRIM ;

\ The twin of habu2.f BDRAINPRETRUST. The pending pre-trust defer table at
\ PD-TABLE-OFF is a count and PD-SLOT byte slots, each a name and a signature
\ with their lengths.

: PD-COUNT ( -- mem ) DATA-REG PD-TABLE-OFF MEM-OFF ;

\ r8 = the base of the pending slot whose index rcx holds.
: SLOT-BASE, ( -- )
   R8 RCX PD-SLOT >IMM32 ASM-SINK ENC-IMUL-RRI32
   R8 DATA-REG R8 1 PD-TABLE-OFF PD-SLOTS-REL + MEM-IDX ASM-SINK ENC-LEA ;

\ r8 = the top pending slot's base. The count is read again from DATA each
\ time, since a checker call keeps no scratch register. It clobbers rcx.
: TOP-SLOT, ( -- )
   RCX PD-COUNT ASM-SINK ENC-MOV-RM
   RCX ASM-SINK ENC-DEC
   SLOT-BASE, ;

\ Push a string of the slot at r8: the address of its bytes, at the first
\ offset, and its length, the cell at the second.
: PUSH-SLOT, ( n n -- ) {: at:n len:n :}
   RCX R8 at MEM-OFF ASM-SINK ENC-LEA  RCX PUSH,
   RCX R8 len MEM-OFF ASM-SINK ENC-MOV-RM  RCX PUSH, ;

\ DRAIN-PRETRUST ( -- ): replay the table from the top: the target checker's
\ trust-decl with the slot's name and signature, then its checker-defer with
\ the name, then drop the slot. No trust-decl exits EXIT-STATUS:INTERNAL naming it on
\ fd 2; no checker-defer ends the drain with the slot still pending, as the
\ ARM64 twin does.
: DRAIN-BODY ( -- )
   X64CODE:LBL X64CODE:LBL X64CODE:LBL {: next:label absent:label done:label :}
   next X64CODE:LBL,
   RCX PD-COUNT ASM-SINK ENC-MOV-RM
   RCX RCX ASM-SINK ENC-TEST-RR  C-E done JCC,
   NCOMP-DISPATCH:DECL-EFFECT-OFF absent DECL-TARGET,
   TOP-SLOT,
   PD-NAME-OFF PD-NLEN-OFF PUSH-SLOT,
   PD-SIG-OFF PD-SLEN-OFF PUSH-SLOT,
   RAX ASM-SINK ENC-CALL-REG
   NCOMP-DISPATCH:DECL-DEFER-OFF done DECL-TARGET,
   TOP-SLOT,
   PD-NAME-OFF PD-NLEN-OFF PUSH-SLOT,
   RAX ASM-SINK ENC-CALL-REG
   RCX PD-COUNT ASM-SINK ENC-MOV-RM
   RCX ASM-SINK ENC-DEC
   RCX PD-COUNT ASM-SINK ENC-MOV-MR
   next JMP,
   absent X64CODE:LBL,
   S\" trust-decl\n" EXIT-STATUS:INTERNAL STDERR-EXIT,
   done X64CODE:LBL, ;

: SEAL-ROWS, ( -- )
   s" DRAIN-PRETRUST" [: DRAIN-BODY ;] FPRIM ;

\ wide-mark ( -- ) and imm-mark ( -- ): set the flag, DNAME-WIDE or DNAME-IMM,
\ on the newest record, r14 - 1, like BWIDEMARK and
\ C-IMMEDIATE on ARM.
: NEWEST-MARK-BODY ( n -- ) {: flag:n :}
   R8 NDICT-REG DREC >IMM8 ASM-SINK ENC-IMUL-RRI8
   R8 DBASE-AT ASM-SINK ENC-ADD-RM  R8 R8 DREC negate MEM-OFF ASM-SINK ENC-LEA
   RAX flag IMM64,
   RAX R8 REC-FLAGS MEM-OFF ASM-SINK ENC-OR-MR ;

: WIDE-MARK-BODY ( -- ) DNAME-WIDE NEWEST-MARK-BODY ;

: WORDLIST-ROWS, ( -- )
   s" wordlist" [:
      OVERLAY-GUARD,
      RAX WIDN-CELL CELL@,  RAX PUSH,
      RAX ASM-SINK ENC-INC  RAX WIDN-CELL CELL!, ;] FPRIM
   s" get-current" [: RAX CUR-CELL CELL@,  RAX PUSH, ;] PRIM
   s" wide-mark" [: WIDE-MARK-BODY ;] PRIM ;

\ Capture needs address-cell declarations at fixed x86-64 addresses too.

\ The rows are authoritative; the index, rebuilt from them, finds a cell's row
\ by its DATA offset: a slot holds the row's ordinal + 1, 0 when empty.
variable MARK-CELL
: MARK-LBL ( -- label ) MARK-CELL @ >LABEL ;
\ (MARK)'s entry for a request for room.
variable ROOM-CELL
: ROOM-LBL ( -- label ) ROOM-CELL @ >LABEL ;

\ (MARK)'s frame: the key (the cell's offset), its kind, a new mapping, its cells
\ and bytes, the index replaced, the rows indexed, the bucket, the table's base,
\ the rows the table must hold on return (a request's count until the rows are
\ read), nonzero for a request for room, the rdx it was entered with, the notes'
\ count, the one being given, and the notes.
\ A call builds the index at most once and grows the rows at most once, each a
\ mapping and a release, so four 32-byte notes hold all it makes.
0 constant MARK-KEY
8 constant MARK-KIND
16 constant MARK-NEW
24 constant MARK-CAP
32 constant MARK-LEN
40 constant MARK-OLD
48 constant MARK-ROW
56 constant MARK-BUCKET
64 constant MARK-BASE
72 constant MARK-NEED
80 constant MARK-ROOM
88 constant MARK-CALLER
96 constant MARK-NOTED
104 constant MARK-GIVEN
112 constant MARK-NOTES
\ (MARK) and its room entry open a frame record at entry, below the one each
\ calling row opens, so the frame keeps rsp 16-byte aligned for the hook's
\ calls.
MARK-NOTES 4 4 * CELL * + constant MARK-FRAME

\ r11 = the table's header; a syscall clobbers r11.
: MARK-HEADER, ( -- )
   R11 RSP MARK-BASE MOV-LOAD,
   R11 R11 RELOC:XTCELL-N-CELL MEM-OFF ASM-SINK ENC-LEA ;

\ rdx = the rows of the table whose header is r11, r8 = their count.
: MARK-ROWS, ( -- )
   X64CODE:LBL {: mapped:label :}
   R8 R11 0 MOV-LOAD,
   RDX R11 ADDRESS-CELLS:BASE-FIELD MOV-LOAD,
   RAX R11 ADDRESS-CELLS:MODE-FIELD MOV-LOAD,
   RAX RAX ASM-SINK ENC-TEST-RR  C-NE mapped JCC,
   RDX RSP MARK-BASE MEM-OFF ASM-SINK ENC-ADD-RM
   mapped X64CODE:LBL, ;

\ Tasks share the table: its lock is held through lookup, growth and publication.
: MARK-LOCK, ( -- )
   X64CODE:LBL {: retry:label :}
   retry X64CODE:LBL,
   RAX 1 IMM32,
   R11 RSP MARK-BASE MOV-LOAD,
   RAX R11 ADDRESS-CELLS:LOCK-CELL MEM-OFF ASM-SINK ENC-XCHG-MR
   RAX RAX ASM-SINK ENC-TEST-RR  C-NE retry JCC, ;

: MARK-UNLOCK, ( -- )
   RAX ZERO-REG,
   R11 RSP MARK-BASE MOV-LOAD,
   RAX R11 ADDRESS-CELLS:LOCK-CELL MOV-STORE, ;

\ r9 = the next note, its kind written; r10 = 0.
: NOTE-AT, ( n -- ) {: kind:n :}
   R9 RSP MARK-NOTED MOV-LOAD,
   R9 5 >IMM8 ASM-SINK ENC-SHL-RI8
   R9 RSP R9 1 MARK-NOTES MEM-IDX ASM-SINK ENC-LEA
   R10 kind IMM32,  R10 R9 0 MOV-STORE,
   R10 ZERO-REG, ;

: NOTE+, ( -- )
   R9 RSP MARK-NOTED MOV-LOAD,  R9 ASM-SINK ENC-INC  R9 RSP MARK-NOTED MOV-STORE, ;

\ The mapping of rsi bytes at rax, noted and counted. Clobbers r9 and r10.
: MAP-NOTED, ( -- )
   PROVIDED-XT:MEM-MAP-ANON NOTE-AT,
   RSI R9 CELL MOV-STORE,  R10 R9 2 CELL * MOV-STORE,  RAX R9 3 CELL * MOV-STORE,
   NOTE+, ;

\ The release of rsi bytes at rdi, noted before its call: NOTE+, counts it once
\ it succeeds. Clobbers r9 and r10.
: UNMAP-NOTE, ( -- )
   PROVIDED-XT:MEM-MUNMAP NOTE-AT,
   RDI R9 CELL MOV-STORE,  RSI R9 2 CELL * MOV-STORE,  R10 R9 3 CELL * MOV-STORE, ;

\ Gives each note to PROVIDED-XT:MEMORY-CELL's word, ret and fp from the rdx the
\ calling row passed, the return address in its frame record, with the lock
\ let go: the word may mark cells.
: MARK-REPORT, ( -- )
   X64CODE:LBL X64CODE:LBL {: next:label given:label :}
   RAX ZERO-REG,  RAX RSP MARK-GIVEN MOV-STORE,
   next X64CODE:LBL,
      RCX RSP MARK-GIVEN MOV-LOAD,
      RCX RSP MARK-NOTED MEM-OFF ASM-SINK ENC-CMP-RM  C-AE given JCC,
      RAX SHARED-DATA,  RAX RAX PROVIDED-XT:MEMORY-CELL MOV-LOAD,
      RAX RAX ASM-SINK ENC-TEST-RR  C-E given JCC,
      RDX RCX 1 MEM-OFF ASM-SINK ENC-LEA  RDX RSP MARK-GIVEN MOV-STORE,
      RCX 5 >IMM8 ASM-SINK ENC-SHL-RI8
      RCX RSP RCX 1 MARK-NOTES MEM-IDX ASM-SINK ENC-LEA
      RDX RCX 0 MOV-LOAD,  RDX PUSH,
      RDX RCX CELL MOV-LOAD,  RDX PUSH,
      RDX RCX 2 CELL * MOV-LOAD,  RDX PUSH,
      RDX ZERO-REG,  RDX PUSH,  RDX PUSH,  RDX PUSH,  RDX PUSH,
      RDX RCX 3 CELL * MOV-LOAD,  RDX PUSH,
      RCX RSP MARK-CALLER MOV-LOAD,
      RDX RCX 0 MOV-LOAD,  RDX PUSH,
      RCX RCX CELL MEM-OFF ASM-SINK ENC-LEA  RCX PUSH,
      RAX ASM-SINK ENC-CALL-REG
      next JMP,
   given X64CODE:LBL, ;

\ r cells become the bytes of them and of a header of `head` bytes.
: CELL-BYTES, ( r64 n -- ) {: r:r64 head:n :}
   r 3 >IMM8 ASM-SINK ENC-SHL-RI8
   r head >IMM8 ASM-SINK ENC-ADD-RI8 ;

\ MARK-NEW = a mapping of MARK-CAP cells and a header of `head` bytes.
: MARK-MAP, ( n label -- ) {: head:n full:label :}
   RSI RSP MARK-CAP MOV-LOAD,
   RSI head CELL-BYTES,
   RSI RSP MARK-LEN MOV-STORE,
   MAP-ANON,  C-B full JCC,
   RAX RSP MARK-NEW MOV-STORE,
   MAP-NOTED, ;

\ rsi = the index: its address and slot count are checked, not that it is mapped.
: INDEX-SHAPE, ( label -- ) {: bad:label :}
   RSI RSI ASM-SINK ENC-TEST-RR  C-LE bad JCC,
   RAX RSI ASM-SINK ENC-MOV-RR
   RAX 7 >IMM8 ASM-SINK ENC-AND-RI8  C-NE bad JCC,
   RAX $7FFFFFFFFFFFFFFF ADDRESS-CELLS:INDEX-HEADER - IMM64,
   RSI RAX ASM-SINK ENC-CMP-RR  C-A bad JCC,
   RCX RSI ADDRESS-CELLS:INDEX-SLOTS MOV-LOAD,
   RCX 2 >IMM8 ASM-SINK ENC-CMP-RI8  C-L bad JCC,
   RAX ADDRESS-CELLS:INDEX-MAX-SLOTS IMM64,
   RCX RAX ASM-SINK ENC-CMP-RR  C-A bad JCC,
   RAX RCX -1 MEM-OFF ASM-SINK ENC-LEA
   RAX RCX ASM-SINK ENC-TEST-RR  C-NE bad JCC,
   RAX $7FFFFFFFFFFFFFFF IMM64,
   RAX RSI ASM-SINK ENC-SUB-RR
   RCX ADDRESS-CELLS:INDEX-HEADER CELL-BYTES,
   RCX RAX ASM-SINK ENC-CMP-RR  C-A bad JCC, ;

\ rsi = the index, rdx = the rows, r8 = their count, rdi = the key; all are kept.
\ A hit has rax = the row's kind, a miss rcx = the empty bucket; else it is bad.
: INDEX-PROBE, ( label label label -- ) {: hit:label miss:label bad:label :}
   X64CODE:LBL {: probe:label :}
   RAX $9E3779B97F4A7C15 IMM64,
   RCX RDI ASM-SINK ENC-MOV-RR  RCX RAX ASM-SINK ENC-IMUL-RR
   RAX RCX ASM-SINK ENC-MOV-RR  RAX 32 >IMM8 ASM-SINK ENC-SHR-RI8
   RCX RAX ASM-SINK ENC-XOR-RR
   R10 RSI ADDRESS-CELLS:INDEX-SLOTS MOV-LOAD,
   R11 R10 -1 MEM-OFF ASM-SINK ENC-LEA
   RCX R11 ASM-SINK ENC-AND-RR
   R9 RELOC:XTCELL-OFF-MASK IMM64,
   probe X64CODE:LBL,
      R10 R10 ASM-SINK ENC-TEST-RR  C-E bad JCC,
      RAX RSI RCX CELL ADDRESS-CELLS:INDEX-HEADER MEM-IDX ASM-SINK ENC-MOV-RM
      RAX RAX ASM-SINK ENC-TEST-RR  C-E miss JCC,
      RAX ASM-SINK ENC-DEC
      RAX R8 ASM-SINK ENC-CMP-RR  C-AE bad JCC,
      RAX RDX RAX CELL 0 MEM-IDX ASM-SINK ENC-MOV-RM
      \ The key has no kind bits: they are what the row xor the key leaves.
      RAX RDI ASM-SINK ENC-XOR-RR
      RAX R9 ASM-SINK ENC-TEST-RR  C-E hit JCC,
      RCX ASM-SINK ENC-INC  RCX R11 ASM-SINK ENC-AND-RR
      R10 ASM-SINK ENC-DEC  probe JMP, ;

\ MARK-CAP = the least power of two over 1 that holds MARK-NEED rows at half
\ load.
: INDEX-SIZE, ( label -- ) {: full:label :}
   X64CODE:LBL X64CODE:LBL {: size:label sized:label :}
   RAX RSP MARK-NEED MOV-LOAD,
   RCX ADDRESS-CELLS:INDEX-MAX-SLOTS 2 / IMM64,
   RAX RCX ASM-SINK ENC-CMP-RR  C-A full JCC,
   RAX 1 >IMM8 ASM-SINK ENC-SHL-RI8
   R9 2 IMM32,
   size X64CODE:LBL,
      R9 RAX ASM-SINK ENC-CMP-RR  C-AE sized JCC,
      R9 RCX ASM-SINK ENC-CMP-RR  C-A full JCC,
      R9 1 >IMM8 ASM-SINK ENC-SHL-RI8  size JMP,
   sized X64CODE:LBL,
   R9 RSP MARK-CAP MOV-STORE, ;

\ Fills the index rsi from r8 rows at rdx; of two rows with one key the first
\ stays.
: INDEX-FILL, ( label -- ) {: bad:label :}
   X64CODE:LBL X64CODE:LBL X64CODE:LBL
   {: rows:label hole:label built:label :}
   RAX ZERO-REG,  RAX RSP MARK-ROW MOV-STORE,
   rows X64CODE:LBL,
      RCX RSP MARK-ROW MOV-LOAD,
      RCX R8 ASM-SINK ENC-CMP-RR  C-AE built JCC,
      RDI RDX RCX CELL 0 MEM-IDX ASM-SINK ENC-MOV-RM
      RCX ASM-SINK ENC-INC  RCX RSP MARK-ROW MOV-STORE,
      RAX RELOC:XTCELL-OFF-MASK IMM64,  RDI RAX ASM-SINK ENC-AND-RR
      rows hole bad INDEX-PROBE,
   hole X64CODE:LBL,
      RAX RSP MARK-ROW MOV-LOAD,
      RAX RSI RCX CELL ADDRESS-CELLS:INDEX-HEADER MEM-IDX ASM-SINK ENC-MOV-MR
      rows JMP,
   built X64CODE:LBL, ;

\ Replaces the index rsi, 0 for none. The new one is complete before the old is
\ unmapped; a failure leaves the rows, the header and the old index whole.
: INDEX-BUILD, ( label label label label -- )
   {: resume:label full:label bad:label discard:label :}
   X64CODE:LBL {: publish:label :}
   RSI RSP MARK-OLD MOV-STORE,
   full INDEX-SIZE,
   ADDRESS-CELLS:INDEX-HEADER full MARK-MAP,
   MARK-HEADER,  MARK-ROWS,
   RSI RSP MARK-NEW MOV-LOAD,
   RAX RSP MARK-CAP MOV-LOAD,  RAX RSI ADDRESS-CELLS:INDEX-SLOTS MOV-STORE,
   R8 RSI ADDRESS-CELLS:INDEX-COUNT MOV-STORE,
   bad INDEX-FILL,
   RDI RSP MARK-OLD MOV-LOAD,
   RDI RDI ASM-SINK ENC-TEST-RR  C-E publish JCC,
   RSI RDI ADDRESS-CELLS:INDEX-SLOTS MOV-LOAD,
   RSI ADDRESS-CELLS:INDEX-HEADER CELL-BYTES,
   UNMAP-NOTE,  SPAN-RELEASE,  C-B discard JCC,
   NOTE+,
   publish X64CODE:LBL,
   RSI RSP MARK-NEW MOV-LOAD,
   R11 RSP MARK-BASE MOV-LOAD,
   RSI R11 ADDRESS-CELLS:INDEX-CELL MOV-STORE,
   resume JMP, ;

\ r11 = the header of the table whose row r8 is stored: publishes the row's slot,
\ then the index's count, then the table's.
: MARK-COMMIT, ( -- )
   RSI RSP MARK-BASE MOV-LOAD,
   RSI RSI ADDRESS-CELLS:INDEX-CELL MOV-LOAD,
   RCX RSP MARK-BUCKET MOV-LOAD,
   R8 ASM-SINK ENC-INC
   R8 RSI RCX CELL ADDRESS-CELLS:INDEX-HEADER MEM-IDX ASM-SINK ENC-MOV-MR
   R8 RSI ADDRESS-CELLS:INDEX-COUNT MOV-STORE,
   R8 R11 0 MOV-STORE, ;

\ Copies the r8 rows at rdx to MARK-NEW, then unmaps them if they are a mapping.
: MARK-MOVE, ( label -- ) {: discard:label :}
   X64CODE:LBL X64CODE:LBL X64CODE:LBL
   {: copy:label copied:label moved:label :}
   RDI RSP MARK-NEW MOV-LOAD,
   RCX ZERO-REG,
   copy X64CODE:LBL,
      RCX R8 ASM-SINK ENC-CMP-RR  C-AE copied JCC,
      RAX RDX RCX CELL 0 MEM-IDX ASM-SINK ENC-MOV-RM
      RAX RDI RCX CELL 0 MEM-IDX ASM-SINK ENC-MOV-MR
      RCX ASM-SINK ENC-INC  copy JMP,
   copied X64CODE:LBL,
   RAX R11 ADDRESS-CELLS:MODE-FIELD MOV-LOAD,
   RAX RAX ASM-SINK ENC-TEST-RR  C-E moved JCC,
   RDI RDX ASM-SINK ENC-MOV-RR
   RSI R11 ADDRESS-CELLS:CAP-FIELD MOV-LOAD,
   RSI 3 >IMM8 ASM-SINK ENC-SHL-RI8
   UNMAP-NOTE,  SPAN-RELEASE,  C-B discard JCC,
   NOTE+,  MARK-HEADER,
   moved X64CODE:LBL, ;

\ Doubles the rows' r9 cells until they hold MARK-NEED rows and moves the rows
\ there: rdx = the rows, r8 = their count, r11 = the header at `grown`.
: MARK-GROW, ( label label label -- )
   {: full:label discard:label grown:label :}
   X64CODE:LBL {: double:label :}
   RCX RSP MARK-NEED MOV-LOAD,
   double X64CODE:LBL,
   RAX ADDRESS-CELLS:MAX-ENTRIES 2 / IMM64,
   R9 RAX ASM-SINK ENC-CMP-RR  C-A full JCC,
   R9 1 >IMM8 ASM-SINK ENC-SHL-RI8
   R9 RCX ASM-SINK ENC-CMP-RR  C-B double JCC,
   R9 RSP MARK-CAP MOV-STORE,
   0 full MARK-MAP,
   MARK-HEADER,  MARK-ROWS,
   discard MARK-MOVE,
   RDX RSP MARK-NEW MOV-LOAD,
   RDX R11 ADDRESS-CELLS:BASE-FIELD MOV-STORE,
   RAX RSP MARK-CAP MOV-LOAD,
   RAX R11 ADDRESS-CELLS:CAP-FIELD MOV-STORE,
   RAX 1 IMM32,  RAX R11 ADDRESS-CELLS:MODE-FIELD MOV-STORE,
   grown JMP, ;

\ rdi = the cell, rsi = its kind, rdx = the stack pointer at the calling row's
\ entry. A rejected cell is never written: xt! and ptr-cell! store after it
\ returns. At ROOM-LBL rdi = a cell of the table and rsi = the rows to make
\ room for.
: MARK-BODY, ( -- )
   X64CODE:LBL {: start:label :}
   X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL
   X64CODE:LBL X64CODE:LBL X64CODE:LBL
   {: request:label enter:label one:label store:label
      room:label rebuilt:label grown:label held:label none:label :}
   X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL
   X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL
   X64CODE:LBL
   {: finish:label shape:label mapped:label ready:label lookup:label
      hit:label missing:label rebuild:label grow:label release:label
      discard:label full:label kind:label :}
   start LABEL>N MARK-CELL !
   s" (MARK)" start LABEL>N request LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   s" (MARK-ROOM)" request LABEL>N finish LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   request LABEL>N ROOM-CELL !
   start X64CODE:LBL,  RECORD-OPEN,
   RSP MARK-FRAME >IMM32 ASM-SINK ENC-SUB-RI32
   RAX ZERO-REG,  RAX RSP MARK-ROOM MOV-STORE,
   enter JMP,
   request X64CODE:LBL,  RECORD-OPEN,
   RSP MARK-FRAME >IMM32 ASM-SINK ENC-SUB-RI32
   RSI RSP MARK-NEED MOV-STORE,
   RAX 1 IMM32,  RAX RSP MARK-ROOM MOV-STORE,
   enter X64CODE:LBL,
   RDX RSP MARK-CALLER MOV-STORE,
   RAX ZERO-REG,  RAX RSP MARK-NOTED MOV-STORE,
   \ Only a cell whole in the open image is declared, since only an image is
   \ saved: any other declaration, or a request for its room, does nothing.
   RAX BOOT:IMAGE-BASE-CELL CELL@,
   RAX RAX ASM-SINK ENC-TEST-RR  C-E none JCC,
   RAX RSP MARK-BASE MOV-STORE,
   RDI RAX ASM-SINK ENC-SUB-RR
   RCX FIXED-LAYOUT:DATA-SIZE CELL - IMM64,
   RDI RCX ASM-SINK ENC-CMP-RR  C-A none JCC,
   \ A request makes no room for a count, read unsigned, of more cells than the data space holds from its cell on: no allot of that many cells succeeds, so no mark could use the room.
   RCX RSP MARK-ROOM MOV-LOAD,
   RCX RCX ASM-SINK ENC-TEST-RR  C-E held JCC,
   RAX FIXED-LAYOUT:DATA-SIZE IMM64,
   RAX RDI ASM-SINK ENC-SUB-RR
   RAX 3 >IMM8 ASM-SINK ENC-SHR-RI8
   RAX RSP MARK-NEED MEM-OFF ASM-SINK ENC-CMP-RM  C-B none JCC,
   held X64CODE:LBL,
   RDI RSP MARK-KEY MOV-STORE,
   RSI RSP MARK-KIND MOV-STORE,
   MARK-LOCK,
   MARK-HEADER,
   RAX R11 ADDRESS-CELLS:MAGIC-FIELD MEM-OFF ASM-SINK ENC-MOV-RM
   RCX ADDRESS-CELLS:MAGIC IMM64,
   RAX RCX ASM-SINK ENC-CMP-RR  C-NE shape JCC,
   R8 R11 MEM-AT ASM-SINK ENC-MOV-RM
   R9 R11 ADDRESS-CELLS:CAP-FIELD MEM-OFF ASM-SINK ENC-MOV-RM
   R9 R9 ASM-SINK ENC-TEST-RR  C-LE shape JCC,
   RAX ADDRESS-CELLS:MAX-ENTRIES IMM64,
   R9 RAX ASM-SINK ENC-CMP-RR  C-A shape JCC,
   R8 R9 ASM-SINK ENC-CMP-RR  C-A shape JCC,
   RDX R11 ADDRESS-CELLS:BASE-FIELD MEM-OFF ASM-SINK ENC-MOV-RM
   R10 R11 ADDRESS-CELLS:MODE-FIELD MEM-OFF ASM-SINK ENC-MOV-RM
   R10 1 >IMM8 ASM-SINK ENC-CMP-RI8  C-E mapped JCC,
   R10 R10 ASM-SINK ENC-TEST-RR  C-NE shape JCC,
   RAX FIXED-LAYOUT:DATA-SIZE IMM64,
   RDX RAX ASM-SINK ENC-CMP-RR  C-A shape JCC,
   RAX RDX ASM-SINK ENC-SUB-RR
   RAX 3 >IMM8 ASM-SINK ENC-SHR-RI8
   R9 RAX ASM-SINK ENC-CMP-RR  C-A shape JCC,
   RAX RSP MARK-BASE MOV-LOAD,  RDX RAX ASM-SINK ENC-ADD-RR
   ready JMP,
   mapped X64CODE:LBL,
   RDX RDX ASM-SINK ENC-TEST-RR  C-LE shape JCC,
   RAX RDX ASM-SINK ENC-MOV-RR
   RAX 7 >IMM8 ASM-SINK ENC-AND-RI8  C-NE shape JCC,
   RAX $7FFFFFFFFFFFFFFF IMM64,
   RAX RDX ASM-SINK ENC-SUB-RR
   RAX 3 >IMM8 ASM-SINK ENC-SHR-RI8
   R9 RAX ASM-SINK ENC-CMP-RR  C-A shape JCC,
   ready X64CODE:LBL,
   \ A declaration wants one more row than the table holds, a request its count more.
   RCX 1 IMM32,
   RAX RSP MARK-ROOM MOV-LOAD,
   RAX RAX ASM-SINK ENC-TEST-RR  C-E one JCC,
   RCX RSP MARK-NEED MOV-LOAD,
   RAX ADDRESS-CELLS:MAX-ENTRIES IMM64,
   RAX R8 ASM-SINK ENC-SUB-RR
   RCX RAX ASM-SINK ENC-CMP-RR  C-A full JCC,
   one X64CODE:LBL,
   RCX R8 ASM-SINK ENC-ADD-RR
   RCX RSP MARK-NEED MOV-STORE,
   RAX RSP MARK-ROOM MOV-LOAD,
   RAX RAX ASM-SINK ENC-TEST-RR  C-NE room JCC,
   RAX RSP MARK-BASE MOV-LOAD,
   RSI RAX ADDRESS-CELLS:INDEX-CELL MOV-LOAD,
   RSI RSI ASM-SINK ENC-TEST-RR  C-E rebuild JCC,
   shape INDEX-SHAPE,
   RAX RSI ADDRESS-CELLS:INDEX-COUNT MOV-LOAD,
   RAX R8 ASM-SINK ENC-CMP-RR  C-NE rebuild JCC,
   RAX RSI ADDRESS-CELLS:INDEX-SLOTS MOV-LOAD,
   RAX 1 >IMM8 ASM-SINK ENC-SHR-RI8
   R8 RAX ASM-SINK ENC-CMP-RR  C-A shape JCC,
   lookup X64CODE:LBL,
   RDI RSP MARK-KEY MOV-LOAD,
   hit missing shape INDEX-PROBE,
   \ A cell declared again keeps one row: a second would relocate it twice.
   hit X64CODE:LBL,
   RAX RSP MARK-KIND MEM-OFF ASM-SINK ENC-CMP-RM  C-NE kind JCC,
   release JMP,
   missing X64CODE:LBL,
   RAX R8 1 MEM-OFF ASM-SINK ENC-LEA
   R9 RSI ADDRESS-CELLS:INDEX-SLOTS MOV-LOAD,
   R9 1 >IMM8 ASM-SINK ENC-SHR-RI8
   RAX R9 ASM-SINK ENC-CMP-RR  C-A rebuild JCC,
   RCX RSP MARK-BUCKET MOV-STORE,
   MARK-HEADER,
   R9 R11 ADDRESS-CELLS:CAP-FIELD MOV-LOAD,
   R8 R9 ASM-SINK ENC-CMP-RR  C-E grow JCC,
   store X64CODE:LBL,
   RDI RSP MARK-KEY MOV-LOAD,
   RDI RSP MARK-KIND MEM-OFF ASM-SINK ENC-OR-RM
   RDI RDX R8 CELL 0 MEM-IDX ASM-SINK ENC-MOV-MR
   MARK-COMMIT,  release JMP,
   \ Returns once the rows and the index both hold MARK-NEED rows; a growth or
   \ a rebuild comes back here, and neither is asked for twice. r8 = the rows' count.
   room X64CODE:LBL,
   MARK-HEADER,
   R9 R11 ADDRESS-CELLS:CAP-FIELD MOV-LOAD,
   RCX RSP MARK-NEED MOV-LOAD,
   RCX R9 ASM-SINK ENC-CMP-RR  C-A grow JCC,
   RAX RSP MARK-BASE MOV-LOAD,
   RSI RAX ADDRESS-CELLS:INDEX-CELL MOV-LOAD,
   RSI RSI ASM-SINK ENC-TEST-RR  C-E rebuild JCC,
   shape INDEX-SHAPE,
   RAX RSI ADDRESS-CELLS:INDEX-COUNT MOV-LOAD,
   RAX R8 ASM-SINK ENC-CMP-RR  C-NE rebuild JCC,
   RAX RSI ADDRESS-CELLS:INDEX-SLOTS MOV-LOAD,
   RAX 1 >IMM8 ASM-SINK ENC-SHR-RI8
   RCX RSP MARK-NEED MOV-LOAD,
   RCX RAX ASM-SINK ENC-CMP-RR  C-A rebuild JCC,
   release JMP,
   rebuild X64CODE:LBL,
   rebuilt full shape discard INDEX-BUILD,
   rebuilt X64CODE:LBL,
   RAX RSP MARK-ROOM MOV-LOAD,
   RAX RAX ASM-SINK ENC-TEST-RR  C-E lookup JCC,
   room JMP,
   grow X64CODE:LBL,
   full discard grown MARK-GROW,
   grown X64CODE:LBL,
   RAX RSP MARK-ROOM MOV-LOAD,
   RAX RAX ASM-SINK ENC-TEST-RR  C-E store JCC,
   room JMP,
   release X64CODE:LBL,
   MARK-UNLOCK,  MARK-REPORT,
   none X64CODE:LBL,
   RSP MARK-FRAME >IMM32 ASM-SINK ENC-ADD-RI32
   RECORD-CLOSE,  RET,
   discard X64CODE:LBL,
   X64CODE:LBL {: kept:label :}
   RDI RSP MARK-NEW MOV-LOAD,  RSI RSP MARK-LEN MOV-LOAD,
   UNMAP-NOTE,  SPAN-RELEASE,  C-B kept JCC,  NOTE+,
   kept X64CODE:LBL,
   full X64CODE:LBL,
   \ Every branch here leaves the header, rows and index whole, so the throw is
   \ safe to catch.
   MARK-UNLOCK,  MARK-REPORT,
   RAX -9855 IMM64,  THROW,                      \ E-XTCELL-GROW
   \ The die line's lr is the return into the row that called (MARK).
   shape X64CODE:LBL,
   s" E-XTCELL habu: invalid address-cell storage header" EXIT-STATUS:ADDRESS-CELL
   X64CRASH:DIE-LINE-LEAVE,
   kind X64CODE:LBL,
   s" E-XTKIND habu: address cell kind mismatch" EXIT-STATUS:ADDRESS-CELL
   X64CRASH:DIE-LINE-LEAVE,
   finish X64CODE:LBL,  X64CODE:DATA-AFTER, ;

\ A build routes header stores to the image and records their destination in
\ the mapped band below it. The store and its declaration then share a base.
: ROUTE-HEADER, ( -- )
   X64CODE:LBL {: own:label :}
   RCX 0 PEEK,
   R8 RCX ASM-SINK ENC-MOV-RR  R8 DATA-REG ASM-SINK ENC-SUB-RR
   R9 DATA-START IMM64,
   R8 R9 ASM-SINK ENC-CMP-RR  C-AE own JCC,
   R9 BOOT:IMAGE-BASE-CELL CELL@,
   R9 R9 ASM-SINK ENC-TEST-RR  C-E own JCC,
   RCX R9 R8 1 0 MEM-IDX ASM-SINK ENC-LEA
   RCX R9 CELL negate MOV-STORE,
   R8 ROUTED-BYTES IMM64,
   R9 RCX ASM-SINK ENC-MOV-RR  R9 R8 ASM-SINK ENC-SUB-RR
   RCX R9 0 MOV-STORE,
   RCX DSP CELL negate MOV-STORE,
   own X64CODE:LBL, ;

\ record-facts! ( n n -- ): its callers run on the main thread and pass an
\ index from the seal floor to NDICT.
: RECORD-FACTS-BODY ( -- )
   RAX POP,  R9 POP,
   RAX RECORD-AT,
   R9 R8 32 MOV-STORE, ;

\ r9 = the answer. CPUID writes rbx, the data stack pointer, which waits in r8.
\ Leaf 7's EBX bit 29 is SHA; leaf 1's ECX bits 9 and 19 are SSSE3 and SSE4.1.
: SHA256-ASK, ( -- )
   X64CODE:LBL {: told:label :}
   R8 DSP ASM-SINK ENC-MOV-RR
   R9 SHA256-NO IMM32,
   RAX ZERO-REG,  ASM-SINK ENC-CPUID
   RAX 7 >IMM8 ASM-SINK ENC-CMP-RI8  C-B told JCC,
   RAX 1 IMM32,  ASM-SINK ENC-CPUID
   RCX $80200 >IMM32 ASM-SINK ENC-AND-RI32
   RCX $80200 >IMM32 ASM-SINK ENC-CMP-RI32  C-NE told JCC,
   RAX 7 IMM32,  RCX ZERO-REG,  ASM-SINK ENC-CPUID
   RBX $20000000 >IMM32 ASM-SINK ENC-AND-RI32  C-E told JCC,
   R9 SHA256-YES IMM32,
   told X64CODE:LBL,
   DSP R8 ASM-SINK ENC-MOV-RR ;

\ Passes on where the CPU has the instructions, else goes to the label. CPUID
\ costs more than a block's rounds, so the process asks once.
: SHA256-PROBE, ( label -- )
   {: none:label :}
   X64CODE:LBL {: known:label :}
   R11 SHARED-DATA,
   R9 R11 SHA256-CELL MOV-LOAD,
   R9 R9 ASM-SINK ENC-TEST-RR  C-NE known JCC,
   SHA256-ASK,
   R9 R11 SHA256-CELL MOV-STORE,
   known X64CODE:LBL,
   R9 SHA256-YES >IMM8 ASM-SINK ENC-CMP-RI8  C-NE none JCC, ;

\ The constants, two words to a cell, then PSHUFB's byte swap of four words:
\ 34 little-endian cells.
34 CELL * constant SHA256-TABLE-LEN
SHA256-TABLE-LEN BUFFER: SHA256-TABLE

: TABLE-CELL! ( n n -- ) {: v:n k:n :}
   8 0 ?do  v i 8 * rshift >U8  SHA256-TABLE k CELL * i + + c!  loop ;

: SHA256-TABLE-FILL ( -- )
   32 0 ?do
      KK i 2 * cells + @  KK i 2 * 1+ cells + @ 32 lshift or  i TABLE-CELL!
   loop
   $0405060700010203 32 TABLE-CELL!  $0C0D0E0F08090A0B 33 TABLE-CELL! ;
SHA256-TABLE-FILL

: SHA256-TABLE-BYTES ( -- str ) SHA256-TABLE SHA256-TABLE-LEN >str ;

16 constant XMM-BYTES
64 4 * constant SHA256-SWAP

\ The register of schedule quad k, xmm3-xmm6.
: SHA256-W ( n -- xmm ) 4 mod 3 + >XMM ;

: PSHUFD, ( xmm xmm n -- ) >IMM8 ASM-SINK ENC-PSHUFD-RRI8 ;

\ xmm1 = ABEF and xmm2 = CDGH, the first letter the high word, from the low
\ halves of rdi's cells.
: SHA256-LOAD, ( -- )
   XMM3 RDI MEM-AT ASM-SINK ENC-MOVDQU-RM
   XMM4 RDI 16 MEM-OFF ASM-SINK ENC-MOVDQU-RM
   XMM1 RDI 32 MEM-OFF ASM-SINK ENC-MOVDQU-RM
   XMM2 RDI 48 MEM-OFF ASM-SINK ENC-MOVDQU-RM
   5 1 do  i >XMM i >XMM $02 PSHUFD,  loop
   XMM1 XMM3 ASM-SINK ENC-PUNPCKLQDQ-RR
   XMM2 XMM4 ASM-SINK ENC-PUNPCKLQDQ-RR ;

\ Two of the register's words, chosen by the PSHUFD order, as cells k and k + 1.
: SHA256-PAIR, ( xmm n n -- )
   {: src:xmm order:n k:n :}
   XMM0 src order PSHUFD,
   XMM0 XMM0 ASM-SINK ENC-PMOVZXDQ-RR
   XMM0 RDI k CELL * MEM-OFF ASM-SINK ENC-MOVDQU-MR ;

: SHA256-STORE, ( -- )
   XMM1 $0B 0 SHA256-PAIR,  XMM2 $0B 2 SHA256-PAIR,
   XMM1 $01 4 SHA256-PAIR,  XMM2 $01 6 SHA256-PAIR, ;

\ Quad k's register becomes quad k + 4.
: SHA256-SCHEDULE, ( n -- )
   {: k:n :}
   k SHA256-W k 1+ SHA256-W ASM-SINK ENC-SHA256MSG1-RR
   XMM7 k 3 + SHA256-W ASM-SINK ENC-MOVDQA-RR
   XMM7 k 2 + SHA256-W 4 >IMM8 ASM-SINK ENC-PALIGNR-RRI8
   k SHA256-W XMM7 ASM-SINK ENC-PADDD-RR
   k SHA256-W k 3 + SHA256-W ASM-SINK ENC-SHA256MSG2-RR ;

\ Four rounds; r8 = the constants.
: SHA256-QUAD, ( n -- )
   {: k:n :}
   XMM0 R8 k XMM-BYTES * MEM-OFF ASM-SINK ENC-MOVDQU-RM
   XMM0 k SHA256-W ASM-SINK ENC-PADDD-RR
   k 12 < if k SHA256-SCHEDULE, then
   XMM2 XMM1 ASM-SINK ENC-SHA256RNDS2-RR
   XMM0 XMM0 $0E PSHUFD,
   XMM1 XMM2 ASM-SINK ENC-SHA256RNDS2-RR ;

\ The block at rsi; xmm8 = the byte swap.
: SHA256-BLOCK, ( -- )
   4 0 ?do
      i SHA256-W RSI i XMM-BYTES * MEM-OFF ASM-SINK ENC-MOVDQU-RM
      i SHA256-W XMM8 ASM-SINK ENC-PSHUFB-RR
   loop
   XMM9 XMM1 ASM-SINK ENC-MOVDQA-RR  XMM10 XMM2 ASM-SINK ENC-MOVDQA-RR
   16 0 ?do  i SHA256-QUAD,  loop
   XMM1 XMM9 ASM-SINK ENC-PADDD-RR  XMM2 XMM10 ASM-SINK ENC-PADDD-RR ;

\ sha256-blocks ( ^n ^u8 n -- n )
: SHA256-BLOCKS-BODY ( -- )
   X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL
   {: none:label next:label done:label table:label :}
   R10 POP,  RSI POP,  RDI POP,
   R10 R10 ASM-SINK ENC-TEST-RR  C-LE none JCC,
   none SHA256-PROBE,
   RDX R10 ASM-SINK ENC-MOV-RR
   R8 table MOVABS,
   XMM8 R8 SHA256-SWAP MEM-OFF ASM-SINK ENC-MOVDQU-RM
   SHA256-LOAD,
   next X64CODE:LBL,
   SHA256-BLOCK,
   RSI 64 >IMM8 ASM-SINK ENC-ADD-RI8
   R10 ASM-SINK ENC-DEC  C-NE next JCC,
   SHA256-STORE,
   done X64CODE:JMP,
   table SHA256-TABLE-BYTES X64CODE:DATA-AFTER
   none X64CODE:LBL,  X64ASM:RDX ZERO-REG,
   done X64CODE:LBL,  X64ASM:RDX PUSH, ;

\ copy-forward ( ^u8 ^u8 n -- ) source, destination, count. rep movsb moves
\ upward byte by byte: the direction flag starts clear and nothing emits std.
: COPY-FORWARD-BODY ( -- )
   X64CODE:LBL {: done:label :}
   RCX POP,  RDI POP,  RSI POP,
   RCX RCX ASM-SINK ENC-TEST-RR  C-LE done JCC,
   ASM-SINK ENC-REP-MOVSB
   done X64CODE:LBL, ;

\ fill-bytes ( u8 SPAN:span<u8> -- ) value, base, reach.
: FILL-BYTES-BODY ( -- )
   X64CODE:LBL {: done:label :}
   RCX POP,  RDI POP,  RAX POP,
   RCX RCX ASM-SINK ENC-TEST-RR  C-LE done JCC,
   ASM-SINK ENC-REP-STOSB
   done X64CODE:LBL, ;

: SCOPE-ROWS, ( -- )
   MARK-BODY,
   s" xt!" [:
      ROUTE-HEADER, RCX POP, RAX POP,
      RDX FRAME-REG CELL MEM-OFF ASM-SINK ENC-LEA
      RAX ASM-SINK ENC-PUSH  RCX ASM-SINK ENC-PUSH
      RDI RCX ASM-SINK ENC-MOV-RR  RSI ZERO-REG,  MARK-LBL CALL,
      RCX ASM-SINK ENC-POP  RAX ASM-SINK ENC-POP
      RAX RCX MEM-AT ASM-SINK ENC-MOV-MR ;] FPRIM
   s" ptr-cell-mark" [:
      RDI POP,  RDX FRAME-REG CELL MEM-OFF ASM-SINK ENC-LEA
      RSI RELOC:XTCELL-DATA-TAG IMM64,  MARK-LBL CALL, ;] FPRIM
   s" scratch-cell-mark" [:
      RDI POP,  RDX FRAME-REG CELL MEM-OFF ASM-SINK ENC-LEA
      RSI RELOC:XTCELL-DATA-TAG RELOC:XTCELL-SCRATCH-TAG or IMM64,
      MARK-LBL CALL, ;] FPRIM
   s" cell-mark-room" [:
      RSI POP,  RDI POP,  RDX FRAME-REG CELL MEM-OFF ASM-SINK ENC-LEA  ROOM-LBL CALL, ;] FPRIM
   s" ptr-cell!" [:
      ROUTE-HEADER, RCX POP, RAX POP,
      RDX FRAME-REG CELL MEM-OFF ASM-SINK ENC-LEA
      RAX ASM-SINK ENC-PUSH  RCX ASM-SINK ENC-PUSH
      RDI RCX ASM-SINK ENC-MOV-RR  RSI RELOC:XTCELL-DATA-TAG IMM64,  MARK-LBL CALL,
      RCX ASM-SINK ENC-POP  RAX ASM-SINK ENC-POP
      RAX RCX MEM-AT ASM-SINK ENC-MOV-MR ;] FPRIM
   s" record-facts!" [: RECORD-FACTS-BODY ;] PRIM
   s" sha256-blocks" [: SHA256-BLOCKS-BODY ;] PRIM
   s" copy-forward" [: COPY-FORWARD-BODY ;] PRIM
   s" fill-bytes" [: FILL-BYTES-BODY ;] PRIM
   s" tick-order@" [: RAX ZERO-REG,  RAX PUSH,  RAX PUSH, ;] PRIM ;

public

: ENGINE-STATE, ( -- )
   HEAP,  PRINTERS,  HOOKS,
   DICT-COUNT,  SEAL-ROWS,  WORDLIST-ROWS,  SCOPE-ROWS, ;

\ The linked boot has established the VM registers and the main stacks.
: START-RUNTIME, ( -- )
   X64ASM:RSP MAIN-STACK-TOP-CELL CELL!,
   X64BOOT:CB-SELF,  X64ASM:RAX MAIN-THREAD-CELL CELL!, ;

\ The rows an interpreter written in Habu publishes definitions, namespace
\ rows, aliases and package scope through and marks a word immediate with, and
\ the checker overlay's replay rows, whose contracts src/habu/prims.f states:
\ the twins of habu2.f DEFWRITE's bodies and of its `immediate`, C-IMMEDIATE,
\ in each twin's check order. Every rejection of a row with a body comes before
\ the first store: a live task exits EXIT-STATUS:TASK-COMPILE in the four
\ dictionary rows and the replay rows, a protected wid after the seal
\ EXIT-STATUS:SEAL-WORDLIST, and every other rejection
\ EXIT-STATUS:SEAL-VIOLATION. The exception is an open overlay in def-open,
\ namespace-private and alias-record: OVERLAY-GUARD, throws E-OVERLAY-OPEN.
\ Past the checks the index helper exits EXIT-STATUS:SYSTEM when its mapping fails.

private

\ The record writers' frame, where the arguments survive the helper calls.
0 constant DW-NAME                     \ the name's address
8 constant DW-LEN                      \ its length
16 constant DW-WID                     \ the wid
24 constant DW-ARG                     \ the flag, the source's index or the kind
32 constant DW-REC                     \ record NDICT, the one the row writes
40 constant DW-SLOT                    \ the code slot past a long name
48 constant DW-FRAME
$3A constant NAME-COLON                \ a qualified name's separator

: FRAME-OPEN, ( -- ) RSP DW-FRAME >IMM8 ASM-SINK ENC-SUB-RI8 ;
: FRAME-CLOSE, ( -- ) RSP DW-FRAME >IMM8 ASM-SINK ENC-ADD-RI8 ;

: POP-TO, ( n -- ) {: off:n :} RAX POP,  RAX RSP off MOV-STORE, ;

\ A pending definition's record is slot NDICT, the slot a record writer fills.
: NOT-PENDING, ( label -- ) {: bad:label :}
   RAX PEND-CELL CELL@,
   RAX RAX ASM-SINK ENC-TEST-RR  C-NE bad JCC, ;

\ A record past the count would lie on the occurrence numbers.
: DICT-ROOM, ( label -- ) {: bad:label :}
   NDICT-REG DICT-RECORDS >IMM32 ASM-SINK ENC-CMP-RI32  C-AE bad JCC, ;

\ rax = the code ceiling. The definition writers run on main only, whose
\ header holds the cell.
: CEILING, ( -- )
   RAX END-CELL CELL@,  RAX RESERVE >IMM32 ASM-SINK ENC-SUB-RI32 ;

\ The frame's name: reject an empty one, and a long one whose slots at CP
\ would reach the code ceiling. The compares are unsigned and never wrap: a CP
\ already at the ceiling, and a length no region holds, a negative one among
\ them, are rejected rather than added. Clobbers rax rcx rsi.
: NAME-SIZE, ( label -- ) {: bad:label :}
   X64CODE:LBL {: fits:label :}
   RSI RSP DW-LEN MOV-LOAD,
   RSI RSI ASM-SINK ENC-TEST-RR  C-E bad JCC,
   RSI DNAME-INL >IMM8 ASM-SINK ENC-CMP-RI8  C-BE fits JCC,
   CEILING,
   CP-REG RAX ASM-SINK ENC-CMP-RR  C-AE bad JCC,
   RAX CP-REG ASM-SINK ENC-SUB-RR                     \ rax = the room below it
   RSI RAX ASM-SINK ENC-CMP-RR  C-AE bad JCC,   \ the bytes alone reach it
   RCX RSI SLOT-UP,
   RCX RAX ASM-SINK ENC-CMP-RR  C-AE bad JCC,   \ so do their slots
   fits X64CODE:LBL, ;

\ Reject a live record of the frame's name in the frame's wid: the
\ one-wordlist search's probe, FIND-LBL, answers it in rax.
: FRESH, ( label -- ) {: bad:label :}
   RDI RSP DW-NAME MOV-LOAD,  RSI RSP DW-LEN MOV-LOAD,  RDX RSP DW-WID MOV-LOAD,
   FIND-LBL CALL,
   RAX RAX ASM-SINK ENC-TEST-RR  C-NE bad JCC, ;

\ Every wordlist is nonnegative; all negative values are record markers.
: REAL-WID, ( label -- ) {: bad:label :}
   RDX RDX ASM-SINK ENC-TEST-RR  C-S bad JCC, ;

\ rax is a package marker in the current or an imported namespace, else a jump
\ to bad.
: LIVE-NAMESPACE, ( label -- ) {: bad:label :}
   RAX RAX ASM-SINK ENC-TEST-RR  C-NS bad JCC,
   RAX WL:RETIRED >IMM8 ASM-SINK ENC-CMP-RI8  C-E bad JCC,
   RAX WL:RETIRED-NAMESPACE >IMM8 ASM-SINK ENC-CMP-RI8  C-E bad JCC, ;

\ Store the frame's name in record NDICT, whose address DW-REC takes: [16]
\ its length, with DNAME-EXT for a long one; [24] and [32] the bytes inline,
\ zero past them, or [24] the address of a copy at CP, zero-padded to the
\ next code slot, with CP moved to that slot. The copy is stored through the
\ region's alias; the record's pointer keeps its RX address.
: NAME-STORE, ( -- )
   X64CODE:LBL X64CODE:LBL X64CODE:LBL {: banded:label long:label done:label :}
   NDICT-REG RECORD-AT,
   R8 RSP DW-REC MOV-STORE,
   RDI RSP DW-LEN MOV-LOAD,
   RDI DNAME-INL >IMM8 ASM-SINK ENC-CMP-RI8  C-BE banded JCC,
   RDI CP-REG RDI 1 0 MEM-IDX ASM-SINK ENC-LEA
   RDI RDI SLOT-UP,
   RDI RSP DW-SLOT MOV-STORE,
   banded X64CODE:LBL,
   R8 RSP DW-REC MOV-LOAD,
   RSI RSP DW-NAME MOV-LOAD,  RCX RSP DW-LEN MOV-LOAD,
   RAX ZERO-REG,
   RAX R8 REC-NAME MOV-STORE,  RAX R8 REC-NAME CELL + MOV-STORE,
   RCX DNAME-INL >IMM8 ASM-SINK ENC-CMP-RI8  C-A long JCC,
   RCX R8 REC-FLAGS MOV-STORE,
   RDI R8 REC-NAME MEM-OFF ASM-SINK ENC-LEA
   COPY-BYTES,
   done JMP,
   long X64CODE:LBL,
   RAX DNAME-EXT IMM64,  RAX RCX ASM-SINK ENC-OR-RR
   RAX R8 REC-FLAGS MOV-STORE,
   CP-REG R8 REC-NAME MOV-STORE,
   RDI CP-REG ASM-SINK ENC-MOV-RR  RDI WRITE-ALIAS,
   COPY-BYTES,
   RCX RSP DW-SLOT MOV-LOAD,  RCX WRITE-ALIAS,
   RCX RDI ASM-SINK ENC-SUB-RR
   ZERO-BYTES,
   CP-REG RSP DW-SLOT MOV-LOAD,
   done X64CODE:LBL, ;

: PUBLISH-RECORD, ( -- )
   RAX ASM-SINK ENC-PUSH
   RAX NDICT-REG 1 MEM-OFF ASM-SINK ENC-LEA
   OCC-COUNT,
   RAX ASM-SINK ENC-POP
   HIDX-ADD,
   RECORD-PUBLISHED, ;

\ The twin of habu2.f DEFWRITE:HW-RAISE,. Clobbers rax.
: HW-RAISE, ( -- )
   X64CODE:LBL {: keep:label :}
   RAX REPLAY-SCOPE:LATCH CELL@,
   RAX RAX ASM-SINK ENC-TEST-RR  C-E keep JCC,
   RAX REPLAY-SCOPE:HW CELL@,
   NDICT-REG RAX ASM-SINK ENC-CMP-RR  C-BE keep JCC,
   NDICT-REG REPLAY-SCOPE:HW CELL!,
   keep X64CODE:LBL, ;

\ namespace-record ( ^u8 n bool -- n ): habu2.f DEFWRITE:NAMESPACE-RECORD's
\ twin; src/habu/prims.f states its contract.
: NAMESPACE-RECORD-BODY ( label -- ) {: bad:label :}
   X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL {: scan:label next:label clean:label one:label :}
   s" namespace-record" TASK-GUARD,
   FRAME-OPEN,
   DW-ARG POP-TO,  DW-LEN POP-TO,  DW-NAME POP-TO,
   bad NOT-PENDING,
   bad DICT-ROOM,
   bad NAME-SIZE,
   RDI RSP DW-NAME MOV-LOAD,  RSI RSP DW-LEN MOV-LOAD,  RCX ZERO-REG,
   RDX ZERO-REG,                                      \ rdx = a colon seen
   scan X64CODE:LBL,
   RCX RSI ASM-SINK ENC-CMP-RR  C-AE clean JCC,
   RAX RDI RCX 1 0 MEM-IDX ASM-SINK ENC-MOVZX-8-RM
   RAX NAME-COLON >IMM8 ASM-SINK ENC-CMP-RI8  C-NE next JCC,
   RDX RDX ASM-SINK ENC-TEST-RR  C-NE bad JCC,
   RCX RCX ASM-SINK ENC-TEST-RR  C-E bad JCC,
   RAX RCX 1 MEM-OFF ASM-SINK ENC-LEA
   RAX RSI ASM-SINK ENC-CMP-RR  C-AE bad JCC,
   RDX 1 IMM32,
   next X64CODE:LBL,
   RCX ASM-SINK ENC-INC
   scan JMP,
   clean X64CODE:LBL,
   RAX BOOT:NAMESPACE-WL-CELL CELL@,
   RAX RSP DW-WID MOV-STORE,
   bad FRESH,
   NAME-STORE,
   R8 RSP DW-REC MOV-LOAD,
   RAX WIDN-CELL CELL@,
   RAX R8 REC-CODE MOV-STORE,
   RAX ASM-SINK ENC-INC
   RCX ZERO-REG,
   RDX RSP DW-ARG MOV-LOAD,
   RDX RDX ASM-SINK ENC-TEST-RR  C-E one JCC,
   RCX RAX ASM-SINK ENC-MOV-RR  RAX ASM-SINK ENC-INC
   one X64CODE:LBL,
   RCX R8 REC-CODE CELL + MOV-STORE,
   RAX WIDN-CELL CELL!,
   RAX RSP DW-WID MOV-LOAD,  RAX R8 REC-WID MOV-STORE,
   PUBLISH-RECORD,
   HW-RAISE,                                          \ an overlay's row dies at replay-close
   FRAME-CLOSE,
   RAX NDICT-REG -1 MEM-OFF ASM-SINK ENC-LEA  RAX PUSH, ;

\ namespace-private ( n -- ): namespace row n, below NDICT, unsigned, whose [8]
\ is 0, takes a fresh private wid.
: NAMESPACE-PRIVATE-BODY ( label -- ) {: bad:label :}
   s" namespace-private" TASK-GUARD,
   OVERLAY-GUARD,
   RCX POP,
   RCX NDICT-REG ASM-SINK ENC-CMP-RR  C-AE bad JCC,
   RCX RECORD-AT,
   RAX R8 REC-WID MOV-LOAD,
   bad LIVE-NAMESPACE,
   RAX R8 REC-CODE CELL + MOV-LOAD,
   RAX RAX ASM-SINK ENC-TEST-RR  C-NE bad JCC,
   RAX WIDN-CELL CELL@,
   RAX R8 REC-CODE CELL + MOV-STORE,
   RAX ASM-SINK ENC-INC
   RAX WIDN-CELL CELL!,
   DICT-CHANGED, ;

\ alias-record: record NDICT with the source's [0], [8] and IMM, WIDE, TARGET, COPY and immutable VAL
\ bits; a namespace, retired or DNAME-INT source is rejected, whose alias would run an internal body.
: ALIAS-RECORD-BODY ( label -- ) {: bad:label :}
   X64CODE:LBL X64CODE:LBL X64CODE:LBL {: prot:label done:label notval:label :}
   s" alias-record" TASK-GUARD,
   OVERLAY-GUARD,
   FRAME-OPEN,
   DW-WID POP-TO,  DW-ARG POP-TO,  DW-LEN POP-TO,  DW-NAME POP-TO,
   RDX RSP DW-WID MOV-LOAD,
   bad REAL-WID,
   prot OPEN-WID,
   bad NOT-PENDING,
   RCX RSP DW-ARG MOV-LOAD,
   RCX NDICT-REG ASM-SINK ENC-CMP-RR  C-AE bad JCC,
   RCX RECORD-AT,
   RAX R8 REC-WID MOV-LOAD,
   RAX RAX ASM-SINK ENC-TEST-RR  C-S bad JCC,
   RAX DNAME-INT IMM64,
   RAX R8 REC-FLAGS MEM-OFF ASM-SINK ENC-TEST-MR  C-NE bad JCC,
   bad DICT-ROOM,
   bad NAME-SIZE,
   bad FRESH,
   NAME-STORE,
   RDI RSP DW-REC MOV-LOAD,
   RCX RSP DW-ARG MOV-LOAD,  RCX RECORD-AT,           \ r8 = the source
   RAX R8 REC-CODE MOV-LOAD,  RAX RDI REC-CODE MOV-STORE,
   RAX R8 REC-CODE CELL + MOV-LOAD,  RAX RDI REC-CODE CELL + MOV-STORE,
   RAX DNAME-IMM DNAME-WIDE or DNAME-TARGET or DNAME-COPY or DNAME-UNITS or IMM64,
   RAX R8 REC-FLAGS MEM-OFF ASM-SINK ENC-AND-RM
   RAX RDI REC-FLAGS MEM-OFF ASM-SINK ENC-OR-MR
   RAX R8 REC-FLAGS MOV-LOAD,
   RCX DKIND:MASK IMM64,  RAX RCX ASM-SINK ENC-AND-RR
   RCX DKIND:VAL IMM64,  RAX RCX ASM-SINK ENC-CMP-RR  C-NE notval JCC,
      RCX RDI REC-FLAGS MEM-OFF ASM-SINK ENC-OR-MR
   notval X64CODE:LBL,
   RAX RSP DW-WID MOV-LOAD,  RAX RDI REC-WID MOV-STORE,
   PUBLISH-RECORD,
   FRAME-CLOSE,
   done JMP,
   prot X64CODE:LBL,
   FAULT-RECORD:ALIAS-RECORD-SEALED$
   EXIT-STATUS:SEAL-WORDLIST X64CRASH:DIE-LINE-LEAVE,
   done X64CODE:LBL, ;

\ package-scope! ( n n -- ): habu2.f DEFWRITE:PACKAGE-SCOPE's twin;
\ src/habu/prims.f states its contract.
: PACKAGE-SCOPE-BODY ( -- )
   X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL
   X64CODE:LBL
   {: bad:label set:label scan:label part:label top:label store:label done:label :}
   RDX POP,  RCX POP,                                 \ the parent wid, the row
   RCX -1 >IMM8 ASM-SINK ENC-CMP-RI8  C-NE set JCC,
   RDX RDX ASM-SINK ENC-TEST-RR  C-NE bad JCC,  \ only `-1 0` clears
   RAX ZERO-REG,
   RAX PKG-PUB-CELL CELL!,  RAX PKG-PRI-CELL CELL!,
   RAX PKG-PARENT-CELL CELL!,  RAX PKG-REC-CELL CELL!,
   RAX ENCLOSING:PUB CELL!,  RAX ENCLOSING:PRI CELL!,
   RAX ENCLOSING:PARENT CELL!,  RAX ENCLOSING:REC CELL!,
   done JMP,
   set X64CODE:LBL,
   RCX NDICT-REG ASM-SINK ENC-CMP-RR  C-AE bad JCC,
   RCX RECORD-AT,
   RAX R8 REC-WID MOV-LOAD,
   bad LIVE-NAMESPACE,
   R9 R8 REC-CODE CELL + MOV-LOAD,                    \ r9 = the private wid
   R9 R9 ASM-SINK ENC-TEST-RR  C-E bad JCC,
   R8 RSI RAX NAME-LEN,  R8 RDI RAX NAME-AT,
   RCX ZERO-REG,
   scan X64CODE:LBL,
   RCX RSI ASM-SINK ENC-CMP-RR  C-AE top JCC,
   RAX RDI RCX 1 0 MEM-IDX ASM-SINK ENC-MOVZX-8-RM
   RAX NAME-COLON >IMM8 ASM-SINK ENC-CMP-RI8  C-E part JCC,
   RCX ASM-SINK ENC-INC
   scan JMP,
   part X64CODE:LBL,
   RAX PKG-PUB-CELL CELL@,
   RAX RAX ASM-SINK ENC-TEST-RR  C-E bad JCC,  \ no package open
   RAX ENCLOSING:PUB CELL@,
   RAX RAX ASM-SINK ENC-TEST-RR  C-NE bad JCC, \ a part is open
   RAX PKG-PUB-CELL CELL@,  RAX ENCLOSING:PUB CELL!,
   RAX PKG-PRI-CELL CELL@,  RAX ENCLOSING:PRI CELL!,
   RAX PKG-PARENT-CELL CELL@,  RAX ENCLOSING:PARENT CELL!,
   RAX PKG-REC-CELL CELL@,  RAX ENCLOSING:REC CELL!,
   store JMP,
   top X64CODE:LBL,
   RAX ZERO-REG,
   RAX ENCLOSING:PUB CELL!,  RAX ENCLOSING:PRI CELL!,
   RAX ENCLOSING:PARENT CELL!,  RAX ENCLOSING:REC CELL!,
   store X64CODE:LBL,
   RAX R8 REC-CODE MOV-LOAD,
   RAX PKG-PUB-CELL CELL!,  R9 PKG-PRI-CELL CELL!,
   RDX PKG-PARENT-CELL CELL!,  R8 PKG-REC-CELL CELL!,
   done JMP,
   bad X64CODE:LBL,
   FAULT-RECORD:PACKAGE-SCOPE-BAD$
   EXIT-STATUS:SEAL-VIOLATION X64CRASH:DIE-LINE,
   done X64CODE:LBL, ;

\ def-open ( ^u8 n n n -- ) name, wid, kind: record NDICT unpublished, [0]
\ CP past the name, [8] 0, the kind beside the length and the wid in [40];
\ PEND-CELL the record; TSIG, TCSIG, DOESB, CLAUSE and TRUSTED clear;
\ COMP-LATCH-CELL takes the latch. A DKIND:ADDR kind carries DNAME-ALLOC, and
\ DNAME-CELL as well for a variable.
: DEF-OPEN-BODY ( label -- ) {: bad:label :}
   X64CODE:LBL X64CODE:LBL X64CODE:LBL {: latched:label prot:label done:label :}
   s" def-open" TASK-GUARD,
   OVERLAY-GUARD,
   FRAME-OPEN,
   DW-ARG POP-TO,  DW-WID POP-TO,  DW-LEN POP-TO,  DW-NAME POP-TO,
   RAX DKIND:MASK DNAME-CELL or DNAME-ALLOC or DNAME-BUFFER or DNAME-TARGET or invert IMM64,
   RAX RSP DW-ARG MEM-OFF ASM-SINK ENC-TEST-MR  C-NE bad JCC,
   RDX RSP DW-WID MOV-LOAD,
   bad REAL-WID,
   prot OPEN-WID,
   bad NOT-PENDING,
   CEILING,
   CP-REG RAX ASM-SINK ENC-CMP-RR  C-AE bad JCC,
   bad DICT-ROOM,
   bad NAME-SIZE,
   bad FRESH,
   NAME-STORE,
   R8 RSP DW-REC MOV-LOAD,
   CP-REG R8 REC-CODE MOV-STORE,
   RAX ZERO-REG,  RAX R8 REC-CODE CELL + MOV-STORE,
   RAX RSP DW-ARG MOV-LOAD,  RAX R8 REC-FLAGS MEM-OFF ASM-SINK ENC-OR-MR
   RAX RSP DW-WID MOV-LOAD,  RAX R8 REC-WID MOV-STORE,
   R8 RSP DW-REC MOV-LOAD,  R8 PEND-CELL CELL!,
   RAX TKA-CELL CELL@,  RAX PENDTKA-CELL CELL!,  \ keep the name token for source-end location
   RAX ZERO-REG,
   RAX TSIG-A-CELL CELL!,  RAX TSIG-U-CELL CELL!,
   RAX TCSIG-A-CELL CELL!,  RAX TCSIG-U-CELL CELL!,
   RAX DOESB-CELL CELL!,  RAX TRUSTED-CELL CELL!,  RAX CLAUSE-CELL CELL!,
   RAX NCOMP-DISPATCH:COMP-CELL CELL@,
   RAX RAX ASM-SINK ENC-TEST-RR  C-E latched JCC,
   RAX 1 IMM32,
   latched X64CODE:LBL,
   RAX NCOMP-DISPATCH:COMP-LATCH-CELL CELL!,
   FRAME-CLOSE,
   done JMP,
   prot X64CODE:LBL,
   FAULT-RECORD:DEF-OPEN-SEALED$
   EXIT-STATUS:SEAL-WORDLIST X64CRASH:DIE-LINE-LEAVE,
   done X64CODE:LBL, ;

\ The twin of habu2.f DEFWRITE:SAVED,. Clobbers rax.
: SAVED, ( n n bool -- ) {: off:n cell:n save:bool :}
   save if
      RAX off CELL@,  RAX cell CELL!,
   else
      RAX cell CELL@,  RAX off CELL!,
   then ;

\ The twin of habu2.f DEFWRITE:SCOPE,, which names the cells: the scope
\ replay-open saves and replay-close restores beside NDICT and CP. Clobbers rax.
: SCOPE, ( bool -- ) {: save:bool :}
   WIDN-CELL REPLAY-SCOPE:WIDN save SAVED,
   CUR-CELL REPLAY-SCOPE:CUR save SAVED,
   PKG-PUB-CELL REPLAY-SCOPE:PKG-PUB save SAVED,
   PKG-PRI-CELL REPLAY-SCOPE:PKG-PRI save SAVED,
   PKG-PARENT-CELL REPLAY-SCOPE:PKG-PARENT save SAVED,
   PKG-REC-CELL REPLAY-SCOPE:PKG-REC save SAVED,
   ENCLOSING:END ENCLOSING:PUB - 0 do
      ENCLOSING:PUB i +  REPLAY-SCOPE:ENCLOSING i +  save SAVED,
   CELL +loop
   USE-DEPTH-CELL REPLAY-SCOPE:USE-DEPTH save SAVED,
   USE-PKG-SAVE-CELL REPLAY-SCOPE:USE-PKG-SAVE save SAVED,
   USE-MAX 0 ?do
      USE-WIDS-OFF i cells +  REPLAY-SCOPE:USE-WIDS i cells +  save SAVED,
   loop ;

\ replay-open ( -- ): park a pending definition: PEND-CELL and record NDICT's
\ bytes move into REPLAY-SCOPE:PEND and PEND-REC; with a task live it rejects.
: REPLAY-OPEN-BODY ( label -- ) {: bad:label :}
   X64CODE:LBL {: none:label :}
   s" replay-open" TASK-GUARD,
   RAX REPLAY-SCOPE:LATCH CELL@,
   RAX RAX ASM-SINK ENC-TEST-RR  C-NE bad JCC,   \ an overlay is open
   RCX PEND-CELL CELL@,
   RCX RCX ASM-SINK ENC-TEST-RR  C-E none JCC,
   RAX TASKS-LIVE-CELL CELL@,
   RAX RAX ASM-SINK ENC-TEST-RR  C-NE bad JCC,
   NDICT-REG RECORD-AT,
   DREC 0 do  RAX R8 i MOV-LOAD,  RAX REPLAY-SCOPE:PEND-REC i + CELL!,  CELL +loop
   RCX REPLAY-SCOPE:PEND CELL!,
   RAX ZERO-REG,  RAX PEND-CELL CELL!,
   none X64CODE:LBL,
   NDICT-REG REPLAY-SCOPE:NDICT CELL!,
   CP-REG REPLAY-SCOPE:CP CELL!,
   true SCOPE,
   NDICT-REG REPLAY-SCOPE:HW CELL!,
   RAX 1 IMM32,  RAX REPLAY-SCOPE:LATCH CELL!, ;

variable REPLAY-TRAP-CELL
: REPLAY-TRAP-LBL ( -- label ) REPLAY-TRAP-CELL @ >LABEL ;

\ An executed replay record calls the trap, whose die line prints [rsp].
: REPLAY-TRAP-HELPER, ( -- )
   X64CODE:LBL {: end:label :}
   s" (REPLAY-TRAP)" REPLAY-TRAP-LBL LABEL>N end LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   REPLAY-TRAP-LBL X64CODE:LBL,
   s" E-REPLAY-RECORD habu: replay record executed" EXIT-STATUS:INTERNAL X64CRASH:DIE-LINE,
   end X64CODE:LBL,  X64CODE:DATA-AFTER, ;

: REPLAY-REQUIRED, ( label -- ) {: bad:label :}
   RAX REPLAY-SCOPE:LATCH CELL@,
   RAX RAX ASM-SINK ENC-TEST-RR  C-E bad JCC, ;

\ A replay row can bind a checked name, but can only trap if executed.
: REPLAY-RECORD-BODY ( label -- ) {: bad:label :}
   s" replay-record" TASK-GUARD,
   FRAME-OPEN,
   DW-WID POP-TO,  DW-LEN POP-TO,  DW-NAME POP-TO,
   RDX RSP DW-WID MOV-LOAD,  bad REAL-WID,
   bad REPLAY-REQUIRED,
   bad NOT-PENDING,  bad DICT-ROOM,  bad NAME-SIZE,  bad FRESH,
   NAME-STORE,
   R8 RSP DW-REC MOV-LOAD,
   RAX REPLAY-TRAP-LBL MOVABS,  RAX R8 REC-CODE MOV-STORE,
   RAX ZERO-REG,  RAX R8 REC-CODE CELL + MOV-STORE,
   RAX RSP DW-WID MOV-LOAD,  RAX R8 REC-WID MOV-STORE,
   PUBLISH-RECORD,  HW-RAISE,
   FRAME-CLOSE, ;

\ Re-keying admits a wordlist or one of the two retired markers, never a live
\ package marker. Its index is repaired after the store, including restores.
: REPLAY-WID, ( r64 label -- ) {: r:r64 bad:label :}
   X64CODE:LBL {: admitted:label :}
   r r ASM-SINK ENC-TEST-RR  C-NS admitted JCC,
   r WL:RETIRED >IMM8 ASM-SINK ENC-CMP-RI8  C-E admitted JCC,
   r WL:RETIRED-NAMESPACE >IMM8 ASM-SINK ENC-CMP-RI8  C-NE bad JCC,
   admitted X64CODE:LBL, ;

: RECORD-WID-BODY ( label -- ) {: bad:label :}
   s" record-wid!" TASK-GUARD,
   R10 POP,  R9 POP,
   bad REPLAY-REQUIRED,
   R10 NDICT-REG ASM-SINK ENC-CMP-RR  C-AE bad JCC,
   R10 RECORD-AT,
   RAX R8 REC-WID MOV-LOAD,  RAX bad REPLAY-WID,  R9 bad REPLAY-WID,
   R9 R8 REC-WID MOV-STORE,
   RDI R10 ASM-SINK ENC-MOV-RR  REKEY-LBL CALL, ;

\ record-rekey ( n -- ) index, below NDICT: the body checks nothing.
: RECORD-REKEY-BODY ( -- )
   RDI POP,  REKEY-LBL CALL, ;

\ A private wordlist granted inside an overlay may only be withdrawn at or
\ above that overlay's saved WIDN. The namespace row itself remains indexed.
: REPLAY-PRIVATE-BODY ( label -- ) {: bad:label :}
   X64CODE:LBL X64CODE:LBL {: give:label store:label :}
   s" replay-private" TASK-GUARD,
   R10 POP,  RCX POP,
   bad REPLAY-REQUIRED,
   RCX NDICT-REG ASM-SINK ENC-CMP-RR  C-AE bad JCC,
   RCX RECORD-AT,
   RAX R8 REC-WID MOV-LOAD,  bad LIVE-NAMESPACE,
   R9 R8 REC-CODE CELL + MOV-LOAD,
   R10 R10 ASM-SINK ENC-TEST-RR  C-NE give JCC,
   RAX REPLAY-SCOPE:WIDN CELL@,
   R9 RAX ASM-SINK ENC-CMP-RR  C-B bad JCC,
   R9 ZERO-REG,  store JMP,
   give X64CODE:LBL,
   R9 R9 ASM-SINK ENC-TEST-RR  C-NE bad JCC,
   R9 WIDN-CELL CELL@,
   RAX R9 1 MEM-OFF ASM-SINK ENC-LEA  RAX WIDN-CELL CELL!,
   store X64CODE:LBL,
   R9 R8 REC-CODE CELL + MOV-STORE,
   DICT-CHANGED, ;

\ replay-close ( -- ): zero the records [NDICT, HW), which the owner dropped. A
\ parked definition returns, PEND-CELL last.
: REPLAY-CLOSE-BODY ( label -- ) {: bad:label :}
   X64CODE:LBL X64CODE:LBL {: unparked:label done:label :}
   s" replay-close" TASK-GUARD,
   RAX REPLAY-SCOPE:LATCH CELL@,
   RAX RAX ASM-SINK ENC-TEST-RR  C-E bad JCC,    \ no overlay
   bad NOT-PENDING,
   R8 REPLAY-SCOPE:NDICT CELL@,
   NDICT-REG R8 ASM-SINK ENC-CMP-RR  C-B bad JCC,
   R9 REPLAY-SCOPE:HW CELL@,
   NDICT-REG R9 ASM-SINK ENC-CMP-RR  C-A bad JCC,
   R10 REPLAY-SCOPE:CP CELL@,
   CP-REG R10 ASM-SINK ENC-CMP-RR  C-B bad JCC,
   RAX REPLAY-SCOPE:WIDN CELL@,  RDX WIDN-CELL CELL@,
   RDX RAX ASM-SINK ENC-CMP-RR  C-B bad JCC,
   RAX REPLAY-SCOPE:PEND CELL@,
   RAX RAX ASM-SINK ENC-TEST-RR  C-E unparked JCC,
   RAX TASKS-LIVE-CELL CELL@,
   RAX RAX ASM-SINK ENC-TEST-RR  C-NE bad JCC,
   unparked X64CODE:LBL,
   RDI NDICT-REG DREC >IMM8 ASM-SINK ENC-IMUL-RRI8
   RDI DBASE-AT ASM-SINK ENC-ADD-RM
   RCX REPLAY-SCOPE:HW CELL@,  RCX NDICT-REG ASM-SINK ENC-SUB-RR
   RCX RCX DREC >IMM8 ASM-SINK ENC-IMUL-RRI8
   ZERO-BYTES,
   false SCOPE,
   RDI DATA-REG REPLAY-SCOPE:LATCH MEM-OFF ASM-SINK ENC-LEA
   RCX REPLAY-SCOPE:END REPLAY-SCOPE:LATCH - IMM32,
   ZERO-BYTES,
   RDI DATA-REG REPLAY-SCOPE:ENCLOSING MEM-OFF ASM-SINK ENC-LEA
   RCX ENCLOSING:END ENCLOSING:PUB - IMM32,
   ZERO-BYTES,
   RCX REPLAY-SCOPE:PEND CELL@,
   RCX RCX ASM-SINK ENC-TEST-RR  C-E done JCC,
   NDICT-REG RECORD-AT,
   DREC 0 do  RAX REPLAY-SCOPE:PEND-REC i + CELL@,  RAX R8 i MOV-STORE,  CELL +loop
   RCX PEND-CELL CELL!,
   RAX ZERO-REG,  RAX REPLAY-SCOPE:PEND CELL!,
   DREC 0 do  RAX REPLAY-SCOPE:PEND-REC i + CELL!,  CELL +loop
   done X64CODE:LBL, ;

\ replay-widn! ( n -- ): habu2.f DEFWRITE:REPLAY-WIDN's twin; src/habu/prims.f
\ states its contract. The compares are unsigned.
: REPLAY-WIDN-BODY ( label -- ) {: bad:label :}
   s" replay-widn!" TASK-GUARD,
   RCX POP,                                           \ the mark
   RAX REPLAY-SCOPE:LATCH CELL@,
   RAX RAX ASM-SINK ENC-TEST-RR  C-E bad JCC,    \ no overlay
   RAX REPLAY-SCOPE:WIDN CELL@,
   RCX RAX ASM-SINK ENC-CMP-RR  C-B bad JCC,
   RAX WIDN-CELL CELL@,
   RCX RAX ASM-SINK ENC-CMP-RR  C-A bad JCC,
   RCX WIDN-CELL CELL!, ;

\ habu1.f EMIT-BCAP's BODY-SOURCE row for the run rsi/rcx landing at BODYLEN
\ (rax), in the block a run has room in: row i is at BODY-TEXT:BASE-CELL +
\ BODY-TEXT:CAP-CELL + 16i, BODY-TEXT:COUNT-CELL counts them. It keeps rax,
\ rcx, rdx and rsi, and clobbers rdi and r8-r11.
: BODY-ROW, ( -- )
   X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL
   {: pop:label put:label seed:label none:label src:label rowed:label :}
   RCX RCX ASM-SINK ENC-TEST-RR  C-E rowed JCC,
   R8 BODY-TEXT:BASE-CELL CELL@,
   R8 DATA-REG BODY-TEXT:CAP-CELL MEM-OFF ASM-SINK ENC-ADD-RM
   R9 BODY-TEXT:COUNT-CELL CELL@,     \ r8 = the rows, r9 = their count
   pop X64CODE:LBL,
   R9 R9 ASM-SINK ENC-TEST-RR  C-E put JCC,
   R10 R9 ASM-SINK ENC-MOV-RR  R10 4 >IMM8 ASM-SINK ENC-SHL-RI8
   R10 R8 R10 1 2 cells negate MEM-IDX ASM-SINK ENC-MOV-RM   \ the last row's text offset
   R10 RAX ASM-SINK ENC-CMP-RR  C-B put JCC,
   R9 ASM-SINK ENC-DEC  pop JMP,
   put X64CODE:LBL,
   R10 R9 ASM-SINK ENC-MOV-RR  R10 4 >IMM8 ASM-SINK ENC-SHL-RI8
   R10 R8 ASM-SINK ENC-ADD-RR                              \ the new row is at r10
   RAX R10 MEM-AT ASM-SINK ENC-MOV-MR
   R9 ASM-SINK ENC-INC  R9 BODY-TEXT:COUNT-CELL CELL!,
   R9 SRCLOC:INB-CELL CELL@,  R11 INE-CELL CELL@,
   \ The first run is the name, which a head seeds.
   RAX RAX ASM-SINK ENC-TEST-RR  C-E seed JCC,
   RDI PENDTKA-CELL CELL@,
   RDI R9 ASM-SINK ENC-CMP-RR  C-B none JCC,
   RDI R11 ASM-SINK ENC-CMP-RR  C-AE none JCC,
   seed X64CODE:LBL,
   RSI R9 ASM-SINK ENC-CMP-RR  C-B none JCC,
   RSI R11 ASM-SINK ENC-CMP-RR  C-AE none JCC,
   RDI RSI ASM-SINK ENC-MOV-RR  RDI R9 ASM-SINK ENC-SUB-RR  src JMP,
   none X64CODE:LBL,
   RDI BODY-SOURCE:NONE IMM64,
   src X64CODE:LBL,
   RDI R10 CELL MEM-OFF ASM-SINK ENC-MOV-MR
   rowed X64CODE:LBL, ;

\ A capacity doubled to 2^59 is rejected before its map: 17 * 2^58 stays below
\ 2^63, so a block's size never wraps.
59 constant GROW-LIMIT-SHIFT
variable GROW-CELL
: GROW-LBL ( -- label ) GROW-CELL @ >LABEL ;

\ GROW-LBL ( rdx = the text length the block must hold ): the growth of
\ src/habu/layout.f BODY-TEXT, modelled on ADDRESS-CELLS's. The capacity is
\ BODY-TEXT:FIRST-CAP doubled until it holds rdx; it maps 17 times that,
\ copies BODYLEN text bytes to the new base and the rows to new base + new
\ capacity, unmaps the old block when there was one, rebases TCSIG-A when it
\ lies in the old text and stores BASE, CAP and SIZE. A failed map throws
\ E-BODY-TEXT; the old block stays as it was. It keeps rax,
\ rcx, rdx and rsi, and clobbers rdi and r8-r11. Its pushes lie below the frame
\ record it opens at entry.
: GROW-HELPER, ( -- )
   X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL
   {: size:label sized:label kept:label fresh:label :}
   X64CODE:LBL X64CODE:LBL {: fail:label end:label :}
   s" (GROW)" GROW-LBL LABEL>N end LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   GROW-LBL X64CODE:LBL,  RECORD-OPEN,
   RAX ASM-SINK ENC-PUSH  RCX ASM-SINK ENC-PUSH
   RDX ASM-SINK ENC-PUSH  RSI ASM-SINK ENC-PUSH
   R9 BODY-TEXT:FIRST-CAP IMM32,
   size X64CODE:LBL,
   R9 RDX ASM-SINK ENC-CMP-RR  C-AE sized JCC,
   R9 1 >IMM8 ASM-SINK ENC-SHL-RI8
   R10 R9 ASM-SINK ENC-MOV-RR  R10 GROW-LIMIT-SHIFT >IMM8 ASM-SINK ENC-SHR-RI8
   R10 R10 ASM-SINK ENC-TEST-RR  C-NE fail JCC,
   size JMP,
   sized X64CODE:LBL,
   R10 R9 17 >IMM8 ASM-SINK ENC-IMUL-RRI8
   R9 ASM-SINK ENC-PUSH  R10 ASM-SINK ENC-PUSH      \ [rsp] the size, [rsp+8] the capacity
   RSI R10 ASM-SINK ENC-MOV-RR
   MAP-ANON,  C-B fail JCC,
   R8 RAX ASM-SINK ENC-MOV-RR                       \ r8 = the new base
   RDI R8 ASM-SINK ENC-MOV-RR
   RSI BODY-TEXT:BASE-CELL CELL@,  RCX BODYLEN-CELL CELL@,
   COPY-BYTES,                                      \ the text
   RDI R8 ASM-SINK ENC-MOV-RR  RDI RSP CELL MEM-OFF ASM-SINK ENC-ADD-RM
   RSI BODY-TEXT:BASE-CELL CELL@,
   RSI DATA-REG BODY-TEXT:CAP-CELL MEM-OFF ASM-SINK ENC-ADD-RM
   RCX BODY-TEXT:COUNT-CELL CELL@,  RCX 4 >IMM8 ASM-SINK ENC-SHL-RI8
   COPY-BYTES,                                      \ the rows
   RDI BODY-TEXT:BASE-CELL CELL@,
   RDI RDI ASM-SINK ENC-TEST-RR  C-E fresh JCC,
   RSI BODY-TEXT:SIZE-CELL CELL@,
   SPAN-RELEASE,
   fresh X64CODE:LBL,
   RAX TCSIG-A-CELL CELL@,  RDI BODY-TEXT:BASE-CELL CELL@,
   RAX RDI ASM-SINK ENC-SUB-RR
   RAX DATA-REG BODY-TEXT:CAP-CELL MEM-OFF ASM-SINK ENC-CMP-RM  C-AE kept JCC,
   RAX R8 ASM-SINK ENC-ADD-RR  RAX TCSIG-A-CELL CELL!,
   kept X64CODE:LBL,
   R8 BODY-TEXT:BASE-CELL CELL!,
   RAX RSP CELL MEM-OFF ASM-SINK ENC-MOV-RM  RAX BODY-TEXT:CAP-CELL CELL!,
   RAX RSP 0 MEM-OFF ASM-SINK ENC-MOV-RM  RAX BODY-TEXT:SIZE-CELL CELL!,
   RSP 2 cells >IMM8 ASM-SINK ENC-ADD-RI8
   RSI ASM-SINK ENC-POP  RDX ASM-SINK ENC-POP
   RCX ASM-SINK ENC-POP  RAX ASM-SINK ENC-POP
   RECORD-CLOSE,  RET,
   fail X64CODE:LBL,
   RAX -9853 IMM64,  THROW,                      \ E-BODY-TEXT
   end X64CODE:LBL, ;

\ body-capture ( ^u8 n -- ): habu2.f BODY-APPEND's twin, with BODY-ROW,.
\ BODYLEN past the capacity and a length that wraps exit SEAL-VIOLATION; with
\ no block, or none the run and its space fit, GROW-LBL grows it first.
: BODY-APPEND-BODY ( label -- ) {: bad:label :}
   X64CODE:LBL X64CODE:LBL {: grow:label fits:label :}
   RCX POP,  RSI POP,                                 \ the count, the bytes
   RAX BODYLEN-CELL CELL@,
   RAX DATA-REG BODY-TEXT:CAP-CELL MEM-OFF ASM-SINK ENC-CMP-RM  C-A bad JCC,
   RDX RAX ASM-SINK ENC-MOV-RR
   RDX RCX ASM-SINK ENC-ADD-RR  C-B bad JCC,
   RDX 1 >IMM8 ASM-SINK ENC-ADD-RI8  C-B bad JCC,   \ the length past the space
   R8 BODY-TEXT:BASE-CELL CELL@,
   R8 R8 ASM-SINK ENC-TEST-RR  C-E grow JCC,
   RDX DATA-REG BODY-TEXT:CAP-CELL MEM-OFF ASM-SINK ENC-CMP-RM  C-BE fits JCC,
   grow X64CODE:LBL,  GROW-LBL CALL,
   fits X64CODE:LBL,
   BODY-ROW,
   RDI BODY-TEXT:BASE-CELL CELL@,
   RDI RAX ASM-SINK ENC-ADD-RR                        \ the run lands at BODYLEN
   COPY-BYTES,
   RAX STR:SPACE IMM32,
   0 >R8 RDI MEM-AT ASM-SINK ENC-MOV8-MR
   RDX BODYLEN-CELL CELL!, ;

\ ( ^u8 n -- ): the span into the cells aoff and uoff while a
\ definition is pending.
: PENDING-SPAN-BODY ( label n n -- ) {: bad:label aoff:n uoff:n :}
   RCX POP,  RAX POP,
   RDX PEND-CELL CELL@,
   RDX RDX ASM-SINK ENC-TEST-RR  C-E bad JCC,
   RAX aoff CELL!,  RCX uoff CELL!, ;

\ trust-sig! ( ^u8 n -- ): the pending definition's signature span into
\ TSIG-A and TSIG-U.
: TRUST-SIG-BODY ( label -- )
   TSIG-A-CELL TSIG-U-CELL PENDING-SPAN-BODY ;

\ created-sig! ( ^u8 n -- ): the pending definition's `does>` signature
\ span into TCSIG-A and TCSIG-U.
: CREATED-SIG-BODY ( label -- )
   TCSIG-A-CELL TCSIG-U-CELL PENDING-SPAN-BODY ;

\ def-close ( -- ): the pending definition ends: COMP-LATCH-CELL, TSIG, TCSIG,
\ DOESB, CLAUSE, TRUSTED and PEND-CELL clear; before they clear, LASTC-CELL
\ takes the record for a nonzero kind other than DKIND:CAST. Nothing pending,
\ and COMP-LATCH-CELL 0 (no compiler), are rejected.
: DEF-CLOSE-BODY ( label -- ) {: bad:label :}
   X64CODE:LBL {: nolast:label :}
   RDX PEND-CELL CELL@,
   RDX RDX ASM-SINK ENC-TEST-RR  C-E bad JCC,
   RCX NCOMP-DISPATCH:COMP-LATCH-CELL CELL@,
   RCX RCX ASM-SINK ENC-TEST-RR  C-E bad JCC,
   RCX RDX REC-FLAGS MOV-LOAD,                        \ a published body that pushes a cell is the slot `does>` patches, set after the body as the kernel's definers set it
   RAX DKIND:MASK IMM64,  RCX RAX ASM-SINK ENC-AND-RR
   RCX RCX ASM-SINK ENC-TEST-RR  C-E nolast JCC,
   RAX DKIND:CAST IMM64,  RCX RAX ASM-SINK ENC-CMP-RR  C-E nolast JCC,
   RDX LASTC-CELL CELL!,
   nolast X64CODE:LBL,
   RAX ZERO-REG,
   RAX NCOMP-DISPATCH:COMP-LATCH-CELL CELL!,
   RAX TSIG-A-CELL CELL!,  RAX TSIG-U-CELL CELL!,
   RAX TCSIG-A-CELL CELL!,  RAX TCSIG-U-CELL CELL!,
   RAX DOESB-CELL CELL!,  RAX TRUSTED-CELL CELL!,  RAX CLAUSE-CELL CELL!,
   CLEAR-LOCALS,
   RAX PEND-CELL CELL!, ;

\ Trusted recovery drops a rejected REPL line's stack without looping through
\ dynamic depth, which the native compiler cannot certify as a fixed effect.
: STACK-CLEAR-BODY ( -- )
   DSP DATA-REG STACK-ABI:BASE-CELL MOV-LOAD, ;

: IMM-MARK-BODY ( -- ) DNAME-IMM NEWEST-MARK-BODY ;

$C3 constant RET-OP

\ A created word's routine ends `jmp rel32; ret`, its last six bytes: the jump
\ falls through to the return while its displacement is 0, and does-patch aims
\ it at a clause, where ARM64 rewrites the routine's final RET word (habu2.f
\ LDOESPATCH). The slot is found by its position in the record's code.
\ The clause lies in the code region or the kernel's text, as every routine a
\ linked call reaches does, so its displacement fits rel32.

$E9 constant JMP-REL32                 \ the slot's jump
CALL-REL32-OFF 4 + constant JMP-BYTES  \ the jump, to its displacement's end
JMP-BYTES 1+ constant PATCH-SLOT       \ the jump and the return

\ does-patch's frame.
0 constant DP-ENTRY                    \ the clause's entry, 0 for the bare body
8 constant DP-SLOT                     \ the created routine's `jmp rel32`
16 constant DP-XT                      \ the registrar being called
24 constant DP-PATCH                   \ the patched bytes, 0 for an effect-only change
32 constant DP-FRAME

\ Push the name the body capture starts with: its bytes up to the first space
\ or NUL, or all BODYLEN of them. The twin of habu2.f C-PUSH-DREC-NAME.
\ Clobbers rax rcx rdx rsi.
: PUSH-DREC-NAME, ( -- )
   X64CODE:LBL X64CODE:LBL {: scan:label done:label :}
   RSI BODY-TEXT:BASE-CELL CELL@,
   RCX ZERO-REG,
   RDX BODYLEN-CELL CELL@,
   scan X64CODE:LBL,
   RCX RDX ASM-SINK ENC-CMP-RR  C-GE done JCC,
   RAX RSI RCX 1 0 MEM-IDX ASM-SINK ENC-MOVZX-8-RM
   RAX STR:SPACE >IMM8 ASM-SINK ENC-CMP-RI8  C-E done JCC,
   RAX RAX ASM-SINK ENC-TEST-RR  C-E done JCC,
   RCX ASM-SINK ENC-INC
   scan JMP,
   done X64CODE:LBL,
   RSI PUSH,  RCX PUSH, ;

\ Call the registrar in rax with the captured name and CRSIG, the effect the
\ clause declared. A registrar keeps no scratch register.
: RAW-CALL, ( -- )
   RAX RSP DP-XT MOV-STORE,
   PUSH-DREC-NAME,
   RAX CRSIG-A-CELL CELL@,  RAX PUSH,
   RAX CRSIG-U-CELL CELL@,  RAX PUSH,
   RAX RSP DP-XT MOV-LOAD,
   RAX ASM-SINK ENC-CALL-REG ;

\ The twin of habu2.f LASTC-TRUST:PUBLISH: the active checker's trust-raw;
\ without one, with the check hook armed, the target checker's, or the process
\ ends naming it; then the target checker's too unless the active one holds
\ the same operation. With neither a checker nor the hook nothing registers.
: RAW-PUBLISH, ( -- )
   X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL
   {: inactive:label ready:label other:label absent:label done:label :}
   RAX NCOMP-DISPATCH:DECL-CELL CELL@,
   RAX RAX ASM-SINK ENC-TEST-RR  C-E inactive JCC,
   RAX RAX NCOMP-DISPATCH:DECL-RAW-OFF MEM-OFF ASM-SINK ENC-MOV-RM
   RAX RAX ASM-SINK ENC-TEST-RR  C-NE ready JCC,
   inactive X64CODE:LBL,
   RCX HOOK-CELL CELL@,
   RCX RCX ASM-SINK ENC-TEST-RR  C-E done JCC,
   NCOMP-DISPATCH:DECL-RAW-OFF absent DECL-TARGET,
   ready X64CODE:LBL,
   RAW-CALL,
   RCX NCOMP-DISPATCH:DECL-CELL CELL@,
   RCX RCX ASM-SINK ENC-TEST-RR  C-E done JCC,
   NCOMP-DISPATCH:DECL-RAW-OFF done DECL-TARGET,
   RCX NCOMP-DISPATCH:DECL-CELL CELL@,
   RCX RCX ASM-SINK ENC-TEST-RR  C-E other JCC,
   RCX RCX NCOMP-DISPATCH:DECL-RAW-OFF MEM-OFF ASM-SINK ENC-MOV-RM
   RAX RCX ASM-SINK ENC-CMP-RR  C-E done JCC,
   other X64CODE:LBL,
   RAW-CALL,
   done JMP,
   absent X64CODE:LBL,
   s" trust-raw" EXIT-STATUS:INTERNAL STDERR-EXIT,
   done X64CODE:LBL, ;

\ rax = the active checker's operation at offset n of its record; with no
\ record or no operation the process ends naming it.
: OWNER-OP, ( n str -- ) {: off:n t:str :}
   X64CODE:LBL X64CODE:LBL {: absent:label found:label :}
   RAX NCOMP-DISPATCH:DECL-CELL CELL@,
   RAX RAX ASM-SINK ENC-TEST-RR  C-E absent JCC,
   RAX RAX off MEM-OFF ASM-SINK ENC-MOV-RM
   RAX RAX ASM-SINK ENC-TEST-RR  C-NE found JCC,
   absent X64CODE:LBL,
   t EXIT-STATUS:INTERNAL STDERR-EXIT,
   found X64CODE:LBL, ;

\ The active checker publishes width for NDICT-1 through its owner record.
\ A linked engine has that owner even when HOOK-CELL is zero.
: WIDE-PUBLISH, ( -- )
   X64CODE:LBL {: done:label :}
   RAX NCOMP-DISPATCH:DECL-CELL CELL@,
   RAX RAX ASM-SINK ENC-TEST-RR  C-E done JCC,
   NCOMP-DISPATCH:DECL-REC-WIDE-PUBLISH-OFF s" rec-wide-publish" OWNER-OP,
   RAX ASM-SINK ENC-CALL-REG
   done X64CODE:LBL, ;

\ Clear the DKIND of the record LASTC-CELL names and of every record that
\ shares its body: the twin of habu2.f DOESPATCH CLEAR-KIND. An alias
\ (alias-record) copies its source's [0] and DKIND:VAL, so the patch falsifies
\ its stamp too. An alias is newer than its source, so the scan walks the
\ records above LASTC, in every wordlist, and only when LASTC had a stamp.
\ Clobbers rax rcx rdx rsi r8 r10.
: DOES-KIND-CLEAR, ( -- )
   X64CODE:LBL X64CODE:LBL X64CODE:LBL {: scan:label next:label done:label :}
   X64CODE:LBL {: hw:label :}
   R8 LASTC-CELL CELL@,
   RAX R8 REC-FLAGS MOV-LOAD,
   RSI DKIND:MASK invert IMM64,
   RSI R8 REC-FLAGS MEM-OFF ASM-SINK ENC-AND-MR
   RCX DKIND:MASK IMM64,  RAX RCX ASM-SINK ENC-AND-RR  C-E done JCC,
   R10 R8 DREC MEM-OFF ASM-SINK ENC-LEA                 \ the record above LASTC
   scan X64CODE:LBL,
   RAX NDICT-HW-CELL CELL@,
   RAX NDICT-REG ASM-SINK ENC-CMP-RR  C-AE hw JCC,
   RAX NDICT-REG ASM-SINK ENC-MOV-RR
   hw X64CODE:LBL,
   RAX RAX DREC >IMM8 ASM-SINK ENC-IMUL-RRI8
   RAX DBASE-AT ASM-SINK ENC-ADD-RM                    \ the end of every record ever published
   R10 RAX ASM-SINK ENC-CMP-RR  C-AE done JCC,
   R8 LASTC-CELL CELL@,  RCX R8 REC-CODE MOV-LOAD,      \ the patched body
   RDX R10 REC-CODE MOV-LOAD,
   RDX RCX ASM-SINK ENC-CMP-RR  C-NE next JCC,
      RSI DKIND:MASK invert IMM64,
      RSI R10 REC-FLAGS MEM-OFF ASM-SINK ENC-AND-MR
   next X64CODE:LBL,
   R10 DREC >IMM8 ASM-SINK ENC-ADD-RI8
   scan JMP,
   done X64CODE:LBL, ;

: DOES-NONE-CLASS$ ( -- str )
   s" E-DOES-UNCREATED habu: " ;

: DOES-NONE$ ( -- str )
   S\" does> has no created word\n" ;

\ The twin of habu1.f EMIT-DEF-OCC-OVERLAP, which states the rule: rsi names
\ the patched bytes, 0 for an effect-only change; each record from LASTC's slot
\ up that is LASTC or covers rsi has its occurrence cleared, or with the flag
\ reissued. The two kernels emit their own machine code, so the scan is
\ mirrored here. Clobbers rax rcx rdx r8-r11.
: DOES-OCC, ( bool -- ) {: issue:bool :}
   X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL
   {: scan:label span:label hit:label next:label done:label :}
   R10 LASTC-CELL CELL@,
   RAX R10 ASM-SINK ENC-MOV-RR  RAX DBASE-AT ASM-SINK ENC-SUB-RM
   RDX ZERO-REG,  RCX DREC IMM32,  RCX ASM-SINK ENC-DIV
   RCX RAX ASM-SINK ENC-MOV-RR
   scan X64CODE:LBL,
      RCX NDICT-REG ASM-SINK ENC-CMP-RR  C-AE done JCC,
      RCX RECORD-AT,
      R8 R10 ASM-SINK ENC-CMP-RR  C-E hit JCC,
      RSI RSI ASM-SINK ENC-TEST-RR  C-E next JCC,
      R9 R8 REC-WID MEM-OFF ASM-SINK ENC-MOV-RM
      R9 WL:RETIRED >IMM8 ASM-SINK ENC-CMP-RI8  C-E span JCC,
      R9 R9 ASM-SINK ENC-TEST-RR  C-S next JCC,          \ a package record, live or retired
   span X64CODE:LBL,
      R9 R8 REC-CODE MEM-OFF ASM-SINK ENC-MOV-RM
      R9 RSI ASM-SINK ENC-CMP-RR  C-A next JCC,
      R11 R8 REC-CODE CELL + MEM-OFF ASM-SINK ENC-MOV-RM
      R9 R11 ASM-SINK ENC-ADD-RR
      R9 RSI ASM-SINK ENC-CMP-RR  C-BE next JCC,
   hit X64CODE:LBL,
      RAX DEF-OCC:PTR-CELL CELL@,
      issue if
         R11 RAX MEM-AT ASM-SINK ENC-MOV-RM  R11 ASM-SINK ENC-INC
         R11 RAX MEM-AT ASM-SINK ENC-MOV-MR
      else  R11 ZERO-REG,  then
      R11 RAX RCX CELL CELL MEM-IDX ASM-SINK ENC-MOV-MR
   next X64CODE:LBL,
      RCX ASM-SINK ENC-INC  scan JMP,
   done X64CODE:LBL, ;

\ does-patch ( n str -- ) clause entry, facts text. The created word's routine ends in
\ the slot, E9 at slot and C3 at slot+5; entry 0 is the bare body, which keeps its kind.
: DOES-PATCH-BODY ( -- )
   X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL
   {: before:label write:label declared:label nocr:label noshadow:label :}
   X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL
   {: none:label have:label class:label msg:label bare:label :}
   RCX POP,  RCX CRSIG-U-CELL CELL!,
   RCX POP,  RCX CRSIG-A-CELL CELL!,
   RSP DP-FRAME >IMM8 ASM-SINK ENC-SUB-RI8
   DP-ENTRY POP-TO,
   R8 LASTC-CELL CELL@,
   R8 R8 ASM-SINK ENC-TEST-RR  C-E none JCC,
   RAX R8 REC-WID MOV-LOAD,
   RAX WL:RETIRED >IMM8 ASM-SINK ENC-CMP-RI8  C-NE have JCC,
   none X64CODE:LBL,
   class DOES-NONE-CLASS$ STR:LEN STDERR-WRITE,
   SOURCE-PLACE,
   msg DOES-NONE$ STR:LEN STDERR-WRITE,
   X64ASM:RAX 70 IMM32,  THROW,
   class DOES-NONE-CLASS$ X64CODE:DATA-AFTER  msg DOES-NONE$ X64CODE:DATA-AFTER
   have X64CODE:LBL,
   RDX R8 REC-CODE CELL + MOV-LOAD,
   RDX R8 REC-CODE MEM-OFF ASM-SINK ENC-ADD-RM
   RDX RDX PATCH-SLOT negate MEM-OFF ASM-SINK ENC-LEA
   RAX RDX MEM-AT ASM-SINK ENC-MOVZX-8-RM
   RAX JMP-REL32 >IMM32 ASM-SINK ENC-CMP-RI32  C-NE SEAL-TRAP-LBL CALL-IF,
   RAX RDX JMP-BYTES MEM-OFF ASM-SINK ENC-MOVZX-8-RM
   RAX RET-OP >IMM32 ASM-SINK ENC-CMP-RI32  C-NE SEAL-TRAP-LBL CALL-IF,
   RDX RSP DP-SLOT MOV-STORE,
   RSI RDX CALL-REL32-OFF MEM-OFF ASM-SINK ENC-LEA
   RAX RSP DP-ENTRY MOV-LOAD,
   RAX RAX ASM-SINK ENC-TEST-RR  C-NE before JCC,
   0 >R32 RDX CALL-REL32-OFF MEM-OFF ASM-SINK ENC-MOV32-RM
   RAX RAX ASM-SINK ENC-TEST-RR  C-NE before JCC,
   RSI ZERO-REG,
   before X64CODE:LBL,
   RSI RSP DP-PATCH MOV-STORE,
   false DOES-OCC,
   RAX RSP DP-PATCH MOV-LOAD,
   RAX RAX ASM-SINK ENC-TEST-RR  C-E declared JCC,
   RAX RSP DP-ENTRY MOV-LOAD,
   RAX RAX ASM-SINK ENC-TEST-RR  C-E bare JCC,
   DOES-KIND-CLEAR,
   bare X64CODE:LBL,
   RCX RSP DP-SLOT MOV-LOAD,
   RDX ZERO-REG,
   RAX RSP DP-ENTRY MOV-LOAD,
   RAX RAX ASM-SINK ENC-TEST-RR  C-E write JCC,
   RDX RAX ASM-SINK ENC-MOV-RR
   RDX RCX ASM-SINK ENC-SUB-RR
   RDX JMP-BYTES >IMM8 ASM-SINK ENC-SUB-RI8
   write X64CODE:LBL,
   RCX WRITE-ALIAS,
   2 >R32 RCX CALL-REL32-OFF MEM-OFF ASM-SINK ENC-MOV32-MR
   ASM-SINK ENC-CODE-SYNC
   declared X64CODE:LBL,
   RSI RSP DP-PATCH MOV-LOAD,
   true DOES-OCC,
   R11 NCOMP-DISPATCH:DOES-SHADOW-CELL CELL@,
   R11 R11 ASM-SINK ENC-TEST-RR  C-E noshadow JCC,
   RAX LASTC-CELL CELL@,  RAX DBASE-AT ASM-SINK ENC-SUB-RM
   RDX ZERO-REG,  RCX DREC IMM32,  RCX ASM-SINK ENC-DIV
   RAX PUSH,
   RAX RSP DP-ENTRY MOV-LOAD,  RAX PUSH,
   R11 ASM-SINK ENC-CALL-REG
   noshadow X64CODE:LBL,
   RAX CRSIG-U-CELL CELL@,
   RAX RAX ASM-SINK ENC-TEST-RR  C-E nocr JCC,
   RAW-PUBLISH,
   R8 LASTC-CELL CELL@,
   RAX DNAME-WIDE invert IMM64,
   RAX R8 REC-FLAGS MEM-OFF ASM-SINK ENC-AND-MR
   WIDE-PUBLISH,
   RAX ZERO-REG,  RAX CRSIG-A-CELL CELL!,  RAX CRSIG-U-CELL CELL!,
   nocr X64CODE:LBL,
   RSP DP-FRAME >IMM8 ASM-SINK ENC-ADD-RI8 ;

public

\ GROW-LBL, which body-capture calls, comes first.
: DEFINITION, ( -- )
   X64CODE:LBL GROW-CELL !  GROW-HELPER,
   X64CODE:LBL REPLAY-TRAP-CELL !  REPLAY-TRAP-HELPER,
   s" namespace-record" FAULT-RECORD:NAMESPACE-RECORD-BAD$
      [: NAMESPACE-RECORD-BODY ;] REJECTING
   s" namespace-private" FAULT-RECORD:NAMESPACE-PRIVATE-BAD$
      [: NAMESPACE-PRIVATE-BODY ;] REJECTING
   s" alias-record" FAULT-RECORD:ALIAS-RECORD-BAD$
      [: ALIAS-RECORD-BODY ;] REJECTING
   s" package-scope!" [: PACKAGE-SCOPE-BODY ;] PRIM
   s" def-open" FAULT-RECORD:DEF-OPEN-BAD$
      [: DEF-OPEN-BODY ;] REJECTING
   s" body-capture" FAULT-RECORD:BODY-CAPTURE-BAD$
      [: BODY-APPEND-BODY ;] REJECTING
   s" trust-sig!" FAULT-RECORD:TRUST-SIG-BAD$
      [: TRUST-SIG-BODY ;] REJECTING
   s" created-sig!" FAULT-RECORD:CREATED-SIG-BAD$
      [: CREATED-SIG-BODY ;] REJECTING
   s" def-close" FAULT-RECORD:DEF-CLOSE-BAD$
      [: DEF-CLOSE-BODY ;] REJECTING
   s" def-abort" [: DEF-ABORT-BODY ;] PRIM
   s" replay-open" FAULT-RECORD:REPLAY-OPEN-BAD$
      [: REPLAY-OPEN-BODY ;] REJECTING
   s" replay-close" FAULT-RECORD:REPLAY-CLOSE-BAD$
      [: REPLAY-CLOSE-BODY ;] REJECTING
   s" replay-widn!" FAULT-RECORD:REPLAY-WIDN-BAD$
      [: REPLAY-WIDN-BODY ;] REJECTING
   s" replay-record" FAULT-RECORD:REPLAY-RECORD-BAD$
      [: REPLAY-RECORD-BODY ;] REJECTING
   s" record-wid!" FAULT-RECORD:RECORD-WID-BAD$
      [: RECORD-WID-BODY ;] REJECTING
   s" record-rekey" [: RECORD-REKEY-BODY ;] FPRIM
   s" replay-private" FAULT-RECORD:REPLAY-PRIVATE-BAD$
      [: REPLAY-PRIVATE-BODY ;] REJECTING
   s" stack-clear" [: STACK-CLEAR-BODY ;] PRIM
   s" imm-mark" [: IMM-MARK-BODY ;] PRIM
   s" does-patch" [: DOES-PATCH-BODY ;] FPRIM ;

\ The arithmetic, comparison, shuffle, memory and float rows, each the twin of
\ its habu1.f body and written over the shapes below. A row reads its operands
\ where they stand and writes its answer over the deepest cell it consumed, so
\ a row that leaves as many cells as it takes never moves DSP. The guarded
\ stores are the twins of habu1.f BSTORE, BCSTORE and BPLUSSTORE, which
\ compiled stores call rather than inline, and f. is the twin of habu1.f BFDOT,
\ which writes its own line.
\
\ A float is a double's bits in a cell, worked in xmm0 and xmm1. An arithmetic
\ row is the bare SSE instruction between moves, so a NaN it makes or passes is
\ SSE's: $FFF8000000000000 from numbers, where ARM64 makes $7FF8000000000000,
\ and of two NaN operands the deeper, quieted (docs/xcomp.md "The NaN an
\ operation makes").

private

$8000000000000000 constant SIGN-BIT     \ a double's sign

: POKE, ( r64 n -- ) {: r:r64 depth:n :}
   r DSP depth 1+ CELL * negate MEM-OFF ASM-SINK ENC-MOV-MR ;

: TOP!, ( r64 -- ) 0 POKE, ;

\ ( a b -- a ): rax = a and rcx = b; the row writes its answer over a.
: PAIR, ( -- ) RCX POP,  RAX 0 PEEK, ;

\ setcc into the register's low byte, which leaves the flags as they are.
: SET8, ( condition r64 -- ) R64>N >R8 ASM-SINK ENC-SETCC ;

\ The register's low byte, 0 or 1, as a flag cell: zero or all ones.
: BYTE>FLAG, ( r64 -- ) {: r:r64 :}
   r r R64>N >R8 ASM-SINK ENC-MOVZX-8-RR  r ASM-SINK ENC-NEG ;

: FLAG, ( condition r64 -- ) {: c:condition r:r64 :}
   c r SET8,  r BYTE>FLAG, ;

\ ( a b -- flag ): a against b, signed.
: COMPARE, ( condition -- ) {: c:condition :}
   PAIR,  RAX RCX ASM-SINK ENC-CMP-RR  c RAX FLAG,  RAX TOP!, ;

: ZERO-COMPARE, ( condition -- ) {: c:condition :}
   RAX 0 PEEK,  RAX RAX ASM-SINK ENC-TEST-RR  c RAX FLAG,  RAX TOP!, ;

\ ( a b -- a|b ): b where a stands in the relation to b, else a, as habu1.f
\ BMIN and BMAX keep a unless it is past b.
: EXTREME, ( condition -- ) {: c:condition :}
   PAIR,  RAX RCX ASM-SINK ENC-CMP-RR  c RAX RCX ASM-SINK ENC-CMOVCC  RAX TOP!, ;

\ ( a -- |a| ): the sign smeared over rcx flips a negative a and adds one, so
\ MIN-N stays MIN-N as habu1.f BABS's negation leaves it. No branch and no
\ call: the row is marked scalar.
: ABS-BODY ( -- )
   RAX 0 PEEK,  RCX RAX ASM-SINK ENC-MOV-RR  RCX 63 >IMM8 ASM-SINK ENC-SAR-RI8
   RAX RCX ASM-SINK ENC-XOR-RR  RAX RCX ASM-SINK ENC-SUB-RR  RAX TOP!, ;

\ ( n -- n ): xor 63 turns bsr's index of the highest set bit into the count
\ above it, and turns the 127 cmove gives a zero into 64.
: CLZ-BODY ( -- )
   RCX 127 >IMM32 ASM-SINK ENC-MOV-RI32  RAX 0 PEEK,
   RAX RAX ASM-SINK ENC-BSR  C-E RAX RCX ASM-SINK ENC-CMOVCC
   RAX 63 >IMM8 ASM-SINK ENC-XOR-RI8  RAX TOP!, ;

\ ( n -- n ): bsf's index of the lowest set bit is the count below it, and
\ cmove gives a zero 64.
: CTZ-BODY ( -- )
   RCX 64 >IMM32 ASM-SINK ENC-MOV-RI32  RAX 0 PEEK,
   RAX RAX ASM-SINK ENC-BSF  C-E RAX RCX ASM-SINK ENC-CMOVCC  RAX TOP!, ;

\ ( a b -- ): rax = a / b toward zero, rdx = a mod b; idiv raises #DE on 0,
\ untested, and on MIN-N -1, so -1 negates: MIN-N stays MIN-N, remainder 0.
: DIVIDE, ( -- )
   X64CODE:LBL X64CODE:LBL {: hot:label done:label :}
   RCX POP,  RAX POP,
   RCX -1 >IMM32 ASM-SINK ENC-CMP-RI32  C-NE hot JCC,
   RAX ASM-SINK ENC-NEG  RDX ZERO-REG,  done JMP,
   hot X64CODE:LBL,
   ASM-SINK ENC-CQO  RCX ASM-SINK ENC-IDIV
   done X64CODE:LBL, ;

: CFETCH, ( r64 r64 -- ) {: d:r64 a:r64 :}
   d a MEM-AT ASM-SINK ENC-MOVZX-8-RM ;

\ ( a b -- a ): xmm0 = a and xmm1 = b.
: FPAIR, ( -- )
   PAIR,  XMM0 RAX ASM-SINK ENC-MOVQ-XR  XMM1 RCX ASM-SINK ENC-MOVQ-XR ;

\ ( a b c -- a ): xmm0 = a, xmm1 = b and xmm2 = c.
: FTRIPLE, ( -- )
   RDX POP,  FPAIR,  XMM2 RDX ASM-SINK ENC-MOVQ-XR ;

\ ( a -- a ): xmm0 = a and xmm1 = 0.0.
: FZERO, ( -- )
   RAX 0 PEEK,  XMM0 RAX ASM-SINK ENC-MOVQ-XR  XMM1 XMM1 ASM-SINK ENC-XORPD-RR ;

\ ( a -- a ): xmm0 = a.
: FONE, ( -- )  RAX 0 PEEK,  XMM0 RAX ASM-SINK ENC-MOVQ-XR ;

\ Write xmm0 over the top cell.
: FCLOSE, ( -- )  RAX XMM0 ASM-SINK ENC-MOVQ-RX  RAX TOP!, ;

\ All ones over the top cell where c holds for ucomisd x, y. An unordered pair
\ sets ZF, PF and CF, so A and AE are false when either is a NaN.
: FCOMPARE, ( xmm xmm condition -- ) {: x:xmm y:xmm c:condition :}
   x y ASM-SINK ENC-UCOMISD-RR  c RAX FLAG,  RAX TOP!, ;

\ All ones over the top cell where x = y: equal and ordered.
: FEQ, ( xmm xmm -- ) {: x:xmm y:xmm :}
   x y ASM-SINK ENC-UCOMISD-RR
   C-E RAX SET8,  C-NP RCX SET8,
   RAX RCX ASM-SINK ENC-AND-RR  RAX BYTE>FLAG,  RAX TOP!, ;

: F>S-BODY ( -- )
   RAX 0 PEEK,  XMM0 RAX ASM-SINK ENC-MOVQ-XR
   RAX XMM0 RCX XMM1 ASM-SINK X64FLOAT:ENC-FLOAT>INT  RAX TOP!, ;

: STORE-BODY ( -- )
   RCX POP,  RAX POP,
   RAX RCX MEM-AT ASM-SINK ENC-MOV-MR ;

: CSTORE-BODY ( -- )
   RCX POP,  RAX POP,
   RAX R64>N >R8 RCX MEM-AT ASM-SINK ENC-MOV8-MR ;

: ADDSTORE-BODY ( -- )
   RCX POP,  RAX POP,
   RAX RCX MEM-AT ASM-SINK ENC-ADD-MR ;

\ f.'s frame, written downward from its top: a sign, 19 integer digits, the
\ point, six fraction digits and the newline are 28 bytes.
32 constant FDOT-BYTES
1000000 constant FRAC-SCALE             \ six fraction digits
6 constant FRAC-DIGITS

\ Put the low byte of a register one below rsi, which moves down to it.
: PUT, ( r64 -- ) {: r:r64 :}
   RSI ASM-SINK ENC-DEC
   r R64>N >R8 RSI MEM-AT ASM-SINK ENC-MOV8-MR ;

: CHAR, ( n -- ) {: c:n :}  RCX c IMM32,  RCX PUT, ;

\ rax = ARM64 fcvtzs of a finite double that is not negative, which is all f.
\ converts. cvttsd2si answers MIN-N past a cell, where fcvtzs saturates to
\ MAX-N: MIN-N's sign smeared over rcx flips it to MAX-N. It clobbers rcx.
: TRUNC-MAG, ( xmm -- ) {: x:xmm :}
   RAX x ASM-SINK ENC-CVTTSD2SI-RR
   RCX RAX ASM-SINK ENC-MOV-RR  RCX 63 >IMM8 ASM-SINK ENC-SAR-RI8
   RAX RCX ASM-SINK ENC-XOR-RR ;

\ The twin of habu1.f BFDOT: one write through the output device of `nan` for
\ any NaN, whatever its sign, `inf` or `-inf` for an infinity, else `-` when
\ bit 63 is set, the decimal of I = fcvtzs(|x|), `.` and the six low digits,
\ zero-padded, of fcvtzs((|x| - I) * 1e6); then a newline. |x|'s bits above
\ +inf's are a NaN's.
: FDOT-BODY ( -- )
   X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL
   {: frac:label pos:label nan:label inf:label tail:label :}
   R8 POP,                                          \ the bits
   RSP FDOT-BYTES >IMM8 ASM-SINK ENC-SUB-RI8
   RSI RSP FDOT-BYTES MEM-OFF ASM-SINK ENC-LEA
   STR:LF CHAR,
   RAX R8 ASM-SINK ENC-MOV-RR
   RAX 1 >IMM8 ASM-SINK ENC-SHL-RI8  RAX 1 >IMM8 ASM-SINK ENC-SHR-RI8
   RCX $7FF0000000000000 IMM64,  RAX RCX ASM-SINK ENC-CMP-RR
   C-E inf JCC,  C-A nan JCC,
   XMM1 RAX ASM-SINK ENC-MOVQ-XR                    \ |x|
   XMM1 TRUNC-MAG,  R9 RAX ASM-SINK ENC-MOV-RR      \ r9 = I
   XMM2 XMM2 ASM-SINK ENC-XORPD-RR  XMM2 R9 ASM-SINK ENC-CVTSI2SD-RR
   XMM1 XMM2 ASM-SINK ENC-SUBSD-RR
   RCX FRAC-SCALE IMM32,  XMM2 XMM2 ASM-SINK ENC-XORPD-RR
   XMM2 RCX ASM-SINK ENC-CVTSI2SD-RR
   XMM1 XMM2 ASM-SINK ENC-MULSD-RR
   XMM1 TRUNC-MAG,                                  \ rax = the fraction
   R10 FRAC-DIGITS IMM32,  RCX 10 IMM32,
   frac X64CODE:LBL,
      RDX ZERO-REG,  RCX ASM-SINK ENC-DIV
      RDX [char] 0 >IMM8 ASM-SINK ENC-ADD-RI8  RDX PUT,
      R10 ASM-SINK ENC-DEC  C-NE frac JCC,
   [char] . CHAR,
   RAX R9 ASM-SINK ENC-MOV-RR  DIGITS,
   tail JMP,
   nan X64CODE:LBL,                                 \ "nan", no sign
   [char] n CHAR,  [char] a CHAR,  [char] n CHAR,
   pos JMP,
   inf X64CODE:LBL,                                 \ "inf"
   [char] f CHAR,  [char] n CHAR,  [char] i CHAR,
   tail X64CODE:LBL,
   R8 R8 ASM-SINK ENC-TEST-RR  C-NS pos JCC,
   [char] - CHAR,
   pos X64CODE:LBL,
   RDX RSP FDOT-BYTES MEM-OFF ASM-SINK ENC-LEA  RDX RSI ASM-SINK ENC-SUB-RR
   G-OUT
   RSP FDOT-BYTES >IMM8 ASM-SINK ENC-ADD-RI8 ;

: ARITH-ROWS, ( -- )
   s" +" [: PAIR,  RAX RCX ASM-SINK ENC-ADD-RR  RAX TOP!, ;] PRIM
   s" -" [: PAIR,  RAX RCX ASM-SINK ENC-SUB-RR  RAX TOP!, ;] PRIM
   s" *" [: PAIR,  RAX RCX ASM-SINK ENC-IMUL-RR  RAX TOP!, ;] PRIM
   s" /" [: DIVIDE,  RAX PUSH, ;] PRIM
   s" mod" [: DIVIDE,  RDX PUSH, ;] PRIM
   s" /mod" [: DIVIDE,  RDX PUSH,  RAX PUSH, ;] PRIM
   s" abs" [: ABS-BODY ;] PRIM
   s" min" [: C-G EXTREME, ;] PRIM
   s" max" [: C-L EXTREME, ;] PRIM ;

\ A shift takes its count modulo 64 in cl, as habu1.f's lslv and lsrv do.
: COMPARE-ROWS, ( -- )
   s" =" [: C-E COMPARE, ;] PRIM
   s" <>" [: C-NE COMPARE, ;] PRIM
   s" <" [: C-L COMPARE, ;] PRIM
   s" >" [: C-G COMPARE, ;] PRIM
   s" <=" [: C-LE COMPARE, ;] PRIM
   s" >=" [: C-GE COMPARE, ;] PRIM
   s" 0=" [: C-E ZERO-COMPARE, ;] PRIM
   s" 0<" [: C-L ZERO-COMPARE, ;] PRIM
   s" 0<>" [: C-NE ZERO-COMPARE, ;] PRIM
   s" 1+" [: RAX 0 PEEK,  RAX ASM-SINK ENC-INC  RAX TOP!, ;] PRIM
   s" 1-" [: RAX 0 PEEK,  RAX ASM-SINK ENC-DEC  RAX TOP!, ;] PRIM
   s" and" [: PAIR,  RAX RCX ASM-SINK ENC-AND-RR  RAX TOP!, ;] PRIM
   s" or" [: PAIR,  RAX RCX ASM-SINK ENC-OR-RR  RAX TOP!, ;] PRIM
   s" xor" [: PAIR,  RAX RCX ASM-SINK ENC-XOR-RR  RAX TOP!, ;] PRIM
   s" invert" [: RAX 0 PEEK,  RAX ASM-SINK ENC-NOT  RAX TOP!, ;] PRIM
   s" negate" [: RAX 0 PEEK,  RAX ASM-SINK ENC-NEG  RAX TOP!, ;] PRIM
   s" leading-zeros" [: CLZ-BODY ;] PRIM
   s" trailing-zeros" [: CTZ-BODY ;] PRIM
   s" lshift" [: PAIR,  RAX ASM-SINK ENC-SHL-CL  RAX TOP!, ;] PRIM
   s" rshift" [: PAIR,  RAX ASM-SINK ENC-SHR-CL  RAX TOP!, ;] PRIM ;

: STACK-ROWS, ( -- )
   s" dup" [: RAX 0 PEEK,  RAX PUSH, ;] PRIM
   s" drop" [: DROP, ;] PRIM
   s" swap" [: RAX 0 PEEK,  RCX 1 PEEK,  RAX 1 POKE,  RCX 0 POKE, ;] PRIM
   s" nip" [: RAX POP,  RAX TOP!, ;] PRIM
   s" over" [: RAX 1 PEEK,  RAX PUSH, ;] PRIM
   s" tuck" [: RAX 0 PEEK,  RCX 1 PEEK,  RAX 1 POKE,  RCX 0 POKE,  RAX PUSH, ;] PRIM
   s" rot" [:
      RAX 2 PEEK,  RCX 1 PEEK,  RDX 0 PEEK,
      RCX 2 POKE,  RDX 1 POKE,  RAX 0 POKE, ;] PRIM
   s" -rot" [:
      RAX 2 PEEK,  RCX 1 PEEK,  RDX 0 PEEK,
      RDX 2 POKE,  RAX 1 POKE,  RCX 0 POKE, ;] PRIM
   s" 2dup" [: RAX 1 PEEK,  RCX 0 PEEK,  RAX PUSH,  RCX PUSH, ;] PRIM
   s" 2drop" [: DSP 2 CELL * >IMM8 ASM-SINK ENC-SUB-RI8 ;] PRIM
   s" 2swap" [:
      RAX 3 PEEK,  RCX 2 PEEK,  RDX 1 PEEK,  RSI 0 PEEK,
      RDX 3 POKE,  RSI 2 POKE,  RAX 1 POKE,  RCX 0 POKE, ;] PRIM
   s" 2over" [: RAX 3 PEEK,  RCX 2 PEEK,  RAX PUSH,  RCX PUSH, ;] PRIM ;

\ The views, PTR>N, >str, str> and chars change only the checked type: their bodies are the
\ ret.
: MEMORY-ROWS, ( -- )
   s" @" [: RAX 0 PEEK,  RAX RAX MEM-AT ASM-SINK ENC-MOV-RM  RAX TOP!, ;] PRIM
   s" !" [: STORE-BODY ;] PRIM
   s" ptr-field" [:
      PAIR,  RAX RAX RCX CELL 0 MEM-IDX ASM-SINK ENC-LEA  RAX TOP!, ;] PRIM
   s" byte-view" [: ;] PRIM
   s" cell-view" [: ;] PRIM
   s" PTR>N" [: ;] PRIM
   s" >str" [: ;] PRIM
   s" str>" [: ;] PRIM
   s" >span" [: ;] PRIM
   s" span>" [: ;] PRIM
   s" data" [: DROP, ;] PRIM
   s" len" [: RAX POP,  RAX TOP!, ;] PRIM
   s" +!" [: ADDSTORE-BODY ;] PRIM
   s" c@" [: RAX 0 PEEK,  RAX RAX CFETCH,  RAX TOP!, ;] PRIM
   s" c!" [: CSTORE-BODY ;] PRIM
   s" u16@" [: RAX 0 PEEK,  RAX RAX MEM-AT ASM-SINK ENC-MOVZX-16-RM  RAX TOP!, ;] PRIM
   s" u32@" [: RAX 0 PEEK,  RAX R64>N >R32 RAX MEM-AT ASM-SINK ENC-MOV32-RM  RAX TOP!, ;] PRIM
   s" u16!" [: RCX POP,  RAX POP,  RAX R64>N >R16 RCX MEM-AT ASM-SINK ENC-MOV16-MR ;] PRIM
   s" u32!" [: RCX POP,  RAX POP,  RAX R64>N >R32 RCX MEM-AT ASM-SINK ENC-MOV32-MR ;] PRIM
   s" cells" [: RAX 0 PEEK,  RAX 3 >IMM8 ASM-SINK ENC-SHL-RI8  RAX TOP!, ;] PRIM
   s" cell+" [: RAX 0 PEEK,  RAX CELL >IMM8 ASM-SINK ENC-ADD-RI8  RAX TOP!, ;] PRIM
   s" chars" [: ;] PRIM
   s" char+" [: RAX 0 PEEK,  RAX ASM-SINK ENC-INC  RAX TOP!, ;] PRIM
   s" count" [:
      RAX 0 PEEK,  RCX RAX CFETCH,
      RAX ASM-SINK ENC-INC  RAX TOP!,  RCX PUSH, ;] PRIM ;

: FLOAT-ROWS, ( -- )
   s" f+" [: FPAIR,  XMM0 XMM1 ASM-SINK ENC-ADDSD-RR  FCLOSE, ;] PRIM
   s" f-" [: FPAIR,  XMM0 XMM1 ASM-SINK ENC-SUBSD-RR  FCLOSE, ;] PRIM
   s" f*" [: FPAIR,  XMM0 XMM1 ASM-SINK ENC-MULSD-RR  FCLOSE, ;] PRIM
   s" f/" [: FPAIR,  XMM0 XMM1 ASM-SINK ENC-DIVSD-RR  FCLOSE, ;] PRIM
   s" f<" [: FPAIR,  XMM1 XMM0 C-A FCOMPARE, ;] PRIM
   s" f=" [: FPAIR,  XMM0 XMM1 FEQ, ;] PRIM
   s" f>" [: FPAIR,  XMM0 XMM1 C-A FCOMPARE, ;] PRIM
   s" f<=" [: FPAIR,  XMM1 XMM0 C-AE FCOMPARE, ;] PRIM
   s" f>=" [: FPAIR,  XMM0 XMM1 C-AE FCOMPARE, ;] PRIM
   s" f0<" [: FZERO,  XMM1 XMM0 C-A FCOMPARE, ;] PRIM
   s" f0=" [: FZERO,  XMM0 XMM1 FEQ, ;] PRIM
   s" fabs" [:
      RAX 0 PEEK,  RAX 1 >IMM8 ASM-SINK ENC-SHL-RI8  RAX 1 >IMM8 ASM-SINK ENC-SHR-RI8
      RAX TOP!, ;] PRIM
   s" fnegate" [:
      RAX 0 PEEK,  RCX SIGN-BIT IMM64,  RAX RCX ASM-SINK ENC-XOR-RR  RAX TOP!, ;] PRIM
   s" fsqrt" [: FONE,  XMM0 XMM0 ASM-SINK ENC-SQRTSD-RR  FCLOSE, ;] PRIM
   s" fma" [: FTRIPLE,  XMM0 XMM1 XMM2 ASM-SINK ENC-VFMADD213SD-RR  FCLOSE, ;] PRIM
   s" s>f" [:
      RAX 0 PEEK,  XMM0 XMM0 ASM-SINK ENC-XORPD-RR  XMM0 RAX ASM-SINK ENC-CVTSI2SD-RR
      RAX XMM0 ASM-SINK ENC-MOVQ-RX
      RAX TOP!, ;] PRIM
   s" f>s" [: F>S-BODY ;] PRIM
   \ F32's widen reads xmm0's low 32 bits; narrow converts into a zeroed xmm0,
   \ so the cell's upper 32 bits are zero.
   s" widen" [: FONE,  XMM0 XMM0 ASM-SINK ENC-CVTSS2SD-RR  FCLOSE, ;] PRIM
   s" narrow" [:
      RAX 0 PEEK,  XMM1 RAX ASM-SINK ENC-MOVQ-XR
      XMM0 XMM0 ASM-SINK ENC-XORPD-RR  XMM0 XMM1 ASM-SINK ENC-CVTSD2SS-RR
      FCLOSE, ;] PRIM
   s" f." [: FDOT-BODY ;] FPRIM ;

public

: PURE, ( -- )
   ARITH-ROWS,  COMPARE-ROWS,  STACK-ROWS,  MEMORY-ROWS,  FLOAT-ROWS, ;

private

9 TYPED-BUFFER SCOPE-SITES n

public

: SCOPE-SITE ( n -- label ) SCOPE-SITES @ >LABEL ;

\ The linker fills the immediate of each ten-byte movabs after placement.
\ These are plain bytes, not assembler references that FIXUPS! could replace.
\ One leaf, no frame: rax against each site, the match's kind in rax, else 0.
: SCOPE-OBJECT, ( -- )
   X64CODE:LBL {: end:label :}
   s" (SCOPE-KIND)" SCOPE-KIND-LBL LABEL>N end LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   SCOPE-KIND-LBL X64CODE:LBL,
   9 2 ?do
      X64CODE:LBL {: next:label :}
      X64CODE:LBL dup LABEL>N i SCOPE-SITES ! X64CODE:LBL,
      RDX 0 IMM64,
      RDX RDX ASM-SINK ENC-TEST-RR  C-E next JCC,
      RAX RDX ASM-SINK ENC-CMP-RR  C-NE next JCC,
      RAX i IMM32,  RET,
      next X64CODE:LBL,
   loop
   RAX ZERO-REG,  RET,
   end X64CODE:LBL, ;

;using   \ FIXED-LAYOUT
;using
;using
;using
;package
