\ x86-64-kernel-pure.f - the pure-op rows of the x86-64 kernel
\ (src/habu/kernel-x64.f PURE,) in the booted harness, cross-built for an x86-64
\ peer. The cases are the parity gate's: test/prim-cases.f and
\ test/prim-float-cases.f are included into the open image, each `<overload>
\ CASES <name>` line staging checks against the kernel row of that name.
require src/os/linux-x86-64/kernel.f
require test/x86-64-boot-harness.f
require src/lib/error.f
require src/lib/fmt.f
require src/lib/string.f
require src/arch/x86-64/rt.f
require src/lib/test/assert.f
require src/os/linux-x86-64/sys.f
require test/x86-64-peer-harness.f
require src/arch/x86-64/asm.f
require src/arch/x86-64/icode.f
require src/lib/ieee754.f

package X64K-PURE
using X64ASM
using X64CODE
using X64RT

\ What test/prim-cases.f's includer contract asks an includer for, beside the
\ shapes.
X64HARNESS:MAX-CELL constant MAX-N
X64HARNESS:MIN-CELL constant MIN-N
3 constant BUMP                         \ the addend the `+!` scenario applies

1 constant SETUP-RC                     \ a malformed case set ends the build
$40 constant SUBJ-CAP

SUBJ-CAP BUFFER: SUBJ-BUF
variable SUBJ-U
variable OVERLOAD
variable CASE-N
\ A rejecting case's operands: the routine `catch` runs stages them, and a
\ quotation captures nothing.
variable DV-A
variable DV-B
TYPED-VARIABLE FLOATS bool              \ set while the float sets run

: DATA-REG ( -- r64 ) ENGINE-GPR:X64-RBASE >R64 ;
: DSP ( -- r64 ) ENGINE-GPR:X64-DSTACK >R64 ;
: RCX! ( n -- ) {: v:n :}  RCX v >IMM64 ASM-SINK ENC-MOV-RI64 ;
: N, ( n -- ) X64HARNESS:PUSH, ;
: AT, ( n -- ) X64HARNESS:PUSH-SCRATCH, ;
: CALL ( str -- ) X64HARNESS:CALL-ROW, ;

\ ---- the subject and its case text -------------------------------------------
: SUBJ$ ( -- str ) SUBJ-BUF SUBJ-U @ >str ;

: SUBJ! ( str -- ) {: s:str :}
   s STR:LEN 0= if s" x64k-pure: CASES needs a primitive name" SETUP-RC die then
   s STR:LEN SUBJ-CAP > if s" x64k-pure: primitive name too long" SETUP-RC die then
   s STR:DATA SUBJ-BUF s STR:LEN BYTE-COPY
   s STR:LEN SUBJ-U ! ;

\ `x64k-pure: <name> overload <n> case <k>`, the text a failing check writes,
\ in the string builder: PUSH-TEXT, copies it into the image.
: CASE$ ( -- str )
   SB-RESET
   s" x64k-pure: " SB-APPEND  SUBJ$ SB-APPEND
   s"  overload " SB-APPEND  OVERLOAD @ FMT:SB-INT
   s"  case " SB-APPEND  CASE-N @ FMT:SB-INT
   SB$ ;

: CASE+ ( -- ) CASE-N @ 1+ CASE-N ! ;

\ ---- the checks --------------------------------------------------------------
\ A case pushes its inputs, calls the row, pops each answer against its column
\ and checks the data stack is back where it was. A float case converts through
\ the kernel's `s>f` and `f>s` rows, as prim-parity.f's arms do, except where
\ that row is the subject and in the bit shapes RR-R, RR-F, R-R, R-F and R-N.
\ The checks outnumber the statuses numbered from FIRST-CASE, so each dies
\ through the kernel's `die` row naming its subject and case
\ (X64HARNESS:CHECK-RCX,). A pointer column is a byte offset into the fixture,
\ the harness's DATA scratch cells; a flag column's 1 is the all-ones cell.
: CHECK, ( -- ) CASE$ X64HARNESS:CHECK-RCX, ;

: WANT ( n -- ) {: v:n :}  0 G-POP  v RCX!  CHECK, ;

\ Pop an address and check it lies n bytes into the fixture.
: WANT-AT ( n -- ) {: off:n :}  off AT,  1 G-POP  0 G-POP  CHECK, ;

: FLAG ( n -- n ) negate ;

: SETTLED ( -- )
   RAX DSP ASM-SINK ENC-MOV-RR
   RAX DATA-REG STACK-ABI:BASE-CELL MEM-OFF ASM-SINK ENC-SUB-RM
   0 RCX!  CHECK, ;

\ Pop the window's cells against the digit spelling, top cell first.
: DIGITS ( n -- )
   begin dup 0<> while  dup 10 mod WANT  10 /  repeat drop ;

: ROW ( -- ) SUBJ$ CALL ;

\ A case's input, made a real by the kernel's `s>f` row in a float set.
: IN, ( n -- )
   N,
   FLOATS @ 0= if exit then
   SUBJ$ s" s>f" STR:= if exit then
   s" s>f" CALL ;

\ A case's answer back to a cell: through the kernel's `f>s` row when a float
\ set's answer is a real.
: OUT, ( -- )
   FLOATS @ 0= if exit then
   SUBJ$ s" f>s" STR:= if exit then
   s" f>s" CALL ;

\ ---- the memory scenarios ----------------------------------------------------
\ Each passes the case value through a store row and reads it back through its
\ fetch row, at the fixture's first cell or, for the 16- and 32-bit rows, at
\ offset 1, as prim-parity.f MEM-PRIM does; count also answers the address past
\ the byte.
: STORED ( n -- ) {: v:n :}  v N, 0 AT, s" !" CALL ;

\ The u bytes from the fixture's offset 1, little-endian, each read by `c@`.
: ODD-BYTES, ( n -- ) {: u:n :}
   1 AT, s" c@" CALL
   u 1 ?do  i 1+ AT, s" c@" CALL  i 8 * N, s" lshift" CALL  s" or" CALL  loop ;

: ODD-FETCH ( n str -- ) {: v:n row:str :}
   v N, 1 AT, s" !" CALL  1 AT, row CALL ;

: ODD-STORE ( n str n -- ) {: v:n row:str u:n :}
   0 N, u 1+ AT, s" c!" CALL  v N, 1 AT, row CALL  u 1+ ODD-BYTES, ;

\ `copy-forward` as prim-parity.f runs it: the fixture's 64 bytes set to 1..64,
\ v bytes copied 1 on and then 8 on from $20, answered as their FNV-1a hash.
: COPY-FILL, ( -- )
   $40 0 ?do  i 1+ N, i AT, s" c!" CALL  loop ;

: COPY-HASH, ( -- )
   $CBF29CE484222325 N,
   $40 0 ?do  i AT, s" c@" CALL  s" xor" CALL  $100000001B3 N, s" *" CALL  loop ;

: COPIED ( n -- ) {: v:n :}
   COPY-FILL,
   0 AT, 1 AT, v N, s" copy-forward" CALL
   $20 AT, $28 AT, v N, s" copy-forward" CALL
   COPY-HASH, ;

\ `fill-bytes` as prim-parity.f runs it: v bytes from 1 take $A5 and v bytes
\ from $20 take $5A.
: FILLED ( n -- ) {: v:n :}
   COPY-FILL,
   $A5 N, 1 AT, v N, s" fill-bytes" CALL
   $5A N, $20 AT, v N, s" fill-bytes" CALL
   COPY-HASH, ;

: MEM-SCENARIO ( n -- ) {: v:n :}
   SUBJ$ s" u16@" STR:= if  v s" u16@" ODD-FETCH  exit then
   SUBJ$ s" u32@" STR:= if  v s" u32@" ODD-FETCH  exit then
   SUBJ$ s" u16!" STR:= if  v s" u16!" 2 ODD-STORE  exit then
   SUBJ$ s" u32!" STR:= if  v s" u32!" 4 ODD-STORE  exit then
   SUBJ$ s" !" STR:= if  v STORED  0 AT, s" @" CALL  exit then
   SUBJ$ s" c!" STR:= if  v N, 0 AT, s" c!" CALL  0 AT, s" c@" CALL  exit then
   SUBJ$ s" +!" STR:= if
      v STORED  BUMP N, 0 AT, s" +!" CALL  0 AT, s" @" CALL  exit then
   SUBJ$ s" count" STR:= if
      v N, 0 AT, s" c!" CALL  0 AT, s" count" CALL
      2 G-POP  1 WANT-AT  2 G-PUSH  exit then
   SUBJ$ s" byte-view" STR:= if
      v STORED  0 AT, s" byte-view" CALL s" c@" CALL  exit then
   SUBJ$ s" cell-view" STR:= if
      v N, 0 AT, s" cell-view" CALL s" !" CALL
      0 AT, s" cell-view" CALL s" @" CALL  exit then
   SUBJ$ s" PTR>N" STR:= if v AT, s" PTR>N" CALL 0 AT, s" -" CALL exit then
   SUBJ$ s" copy-forward" STR:= if  v COPIED  exit then
   SUBJ$ s" fill-bytes" STR:= if  v FILLED  exit then
   s" x64k-pure: no memory scenario for " type SUBJ$ type cr
   s" x64k-pure: unwired memory row" SETUP-RC die ;

public

\ ---- test/prim-cases.f's vocabulary ------------------------------------------
: CASES ( n -- )
   OVERLOAD !
   parse-name SUBJ!
   0 CASE-N ! ;
parses: CASES 1

: ;CASES ( -- )
   CASE-N @ 0= if
      s" x64k-pure: empty case set for " type SUBJ$ type cr
      s" x64k-pure: empty case set" SETUP-RC die
   then
   0 SUBJ-U ! ;

: SHUF ( n -- ) {: want:n :}
   CASE+  1 N, 2 N, 3 N, 4 N,  ROW  want DIGITS  SETTLED ;

: NN-N ( n n n -- ) {: a:n b:n want:n :}
   CASE+  a IN, b IN,  ROW OUT,  want WANT  SETTLED ;

: NN-F ( n n n -- ) {: a:n b:n want:n :}
   CASE+  a IN, b IN,  ROW  want FLAG WANT  SETTLED ;

\ A double travels as its bits, so a bit case pushes and pops them as they stand.
\ A NaN answer written $7FF8000000000000 is checked only as a NaN, unequal to
\ itself through the `dup` and `f=` rows, since its sign and payload are the
\ target's (prim-float-cases.f); every other answer by its bits.
: WANT-REAL ( n -- ) {: v:n :}
   v $7FF8000000000000 <> if v WANT exit then
   s" dup" CALL  s" f=" CALL  0 WANT ;

: RR-R ( n n n -- ) {: a:n b:n want:n :}
   CASE+  a N, b N,  ROW  want WANT-REAL  SETTLED ;

: RRR-R ( n n n n -- ) {: a:n b:n c:n want:n :}
   CASE+  a N, b N, c N,  ROW  want WANT-REAL  SETTLED ;

: RR-F ( n n n -- ) {: a:n b:n want:n :}
   CASE+  a N, b N,  ROW  want FLAG WANT  SETTLED ;

: R-R ( n n -- ) {: a:n want:n :}
   CASE+  a N,  ROW  want WANT-REAL  SETTLED ;

: R-F ( n n -- ) {: a:n want:n :}
   CASE+  a N,  ROW  want FLAG WANT  SETTLED ;

: R-N ( n n -- ) {: a:n want:n :}
   CASE+  a N,  ROW  want WANT  SETTLED ;

: FF-F ( n n n -- ) {: a:n b:n want:n :}
   CASE+  a FLAG N, b FLAG N,  ROW  want FLAG WANT  SETTLED ;

: N-N ( n n -- ) {: a:n want:n :}
   CASE+  a IN,  ROW OUT,  want WANT  SETTLED ;

: N-F ( n n -- ) {: a:n want:n :}
   CASE+  a IN,  ROW  want FLAG WANT  SETTLED ;

: NN-NN ( n n n n -- ) {: a:n b:n w1:n w2:n :}
   CASE+  a N, b N,  ROW  w2 WANT  w1 WANT  SETTLED ;

\ The row runs under `catch` in a routine that stages its operands, so a throw
\ leaves the code alone on the stack the case found empty.
: NN-THROWS ( n n n -- ) {: a:n b:n want:n :}
   CASE+  a DV-A !  b DV-B !
   [: DV-A @ N,  DV-B @ N,  ROW ;] X64HARNESS:ROUTINE,
   0 X64HARNESS:PUSH-LABEL,  s" catch" CALL
   want WANT  SETTLED ;

: MEM ( n n -- ) {: v:n want:n :}
   CASE+  v MEM-SCENARIO  want WANT  SETTLED ;

: PN-P ( n n n -- ) {: a:n b:n want:n :}
   CASE+  a AT, b N,  ROW  want WANT-AT  SETTLED ;

: NP-P ( n n n -- ) {: a:n b:n want:n :}
   CASE+  a N, b AT,  ROW  want WANT-AT  SETTLED ;

: PP-N ( n n n -- ) {: a:n b:n want:n :}
   CASE+  a AT, b AT,  ROW  want WANT  SETTLED ;

: P-P ( n n -- ) {: a:n want:n :}
   CASE+  a AT,  ROW  want WANT-AT  SETTLED ;

: PP-F ( n n n -- ) {: a:n b:n want:n :}
   CASE+  a AT, b AT,  ROW  want FLAG WANT  SETTLED ;

private

\ ---- the images --------------------------------------------------------------
: OPEN-IMAGE ( bool -- ) X64HARNESS:BOOT-OPEN, ;

: CLOSE-IMAGE ( str -- )
   0 X64HARNESS:EXPECT-DEPTH,
   X64HARNESS:EXPECT-BALANCED,
   X64HARNESS:BOOT-CLOSE, ;

\ ---- f. ----------------------------------------------------------------------
\ f. writes its line straight to fd 1, as habu1.f BFDOT does, so the image puts
\ a pipe's write end on fd 1 and reads each line back from the read end, whose
\ descriptor it keeps in the scratch cell RFD. A write that small is atomic,
\ and the case reads before the next writes, so each read answers one line.
0 constant RFD
$40 constant GOT                        \ the scratch bytes a read fills
$40 constant GOT-CAP

: KEEP, ( n -- ) AT,  1 G-POP  0 G-POP  RAX RCX MEM-AT ASM-SINK ENC-MOV-MR ;
: RECALL, ( n -- ) AT,  0 G-POP  RAX RAX MEM-AT ASM-SINK ENC-MOV-RM  0 G-PUSH ;

\ ( -- diff ): the OR of the XORs of the text's bytes and the bytes the read
\ left at GOT, 0 when they agree.
: SAME, ( str -- ) {: s:str :}
   LBL LBL {: top:label done:label :}
   s X64HARNESS:PUSH-TEXT,  RCX R64>N G-POP  RDI R64>N G-POP
   GOT AT,  RSI R64>N G-POP
   RAX ZERO-REG,
   top LBL,
      RCX RCX ASM-SINK ENC-TEST-RR  C-E done JCC,
      RDX RSI MEM-AT ASM-SINK ENC-MOVZX-8-RM
      R8 RDI MEM-AT ASM-SINK ENC-MOVZX-8-RM
      RDX R8 ASM-SINK ENC-XOR-RR  RAX RDX ASM-SINK ENC-OR-RR
      RSI ASM-SINK ENC-INC  RDI ASM-SINK ENC-INC  RCX ASM-SINK ENC-DEC
      top JMP,
   done LBL,
   0 G-PUSH ;

\ A double's bits through f., and the line it must write.
: FDOT ( n str -- ) {: bits:n s:str :}
   CASE+  bits N,  ROW
   RFD RECALL,  GOT AT,  GOT-CAP N,  s" read" CALL  s STR:LEN WANT
   s SAME,  0 WANT  SETTLED ;

\ The pipe, its write end made fd 1 and its read end kept.
: FDOT-PIPE ( -- )
   s" pipe" SUBJ!  0 OVERLOAD !  0 CASE-N !
   CASE+  s" pipe" CALL  0 WANT  1 N,  s" dup2" CALL  1 WANT  RFD KEEP,
   SETTLED ;

\ The texts are ARM64 BFDOT's, measured: `nan` for a NaN whatever its sign,
\ `inf` or `-inf` for an infinity, else the sign bit's `-`, the truncated
\ magnitude, which saturates at MAX-N, and the first six digits of the rest,
\ truncated.
: FDOT-CASES ( -- )
   s" f." SUBJ!  0 OVERLOAD !  0 CASE-N !
   0 S\" 0.000000\n" FDOT
   $8000000000000000 S\" -0.000000\n" FDOT
   $BFF8000000000000 S\" -1.500000\n" FDOT
   $3FF00001FE07017C S\" 1.000001\n" FDOT
   1 S\" 0.000000\n" FDOT
   $43DFFFFFFFFFFFFF S\" 9223372036854774784.000000\n" FDOT
   $43E0000000000000 S\" 9223372036854775807.000000\n" FDOT
   $7FF0000000000000 S\" inf\n" FDOT
   $FFF0000000000000 S\" -inf\n" FDOT
   $7FF8000000000000 S\" nan\n" FDOT
   $FFF8000000000000 S\" nan\n" FDOT
   0 SUBJ-U ! ;

T-RESET
X64HARNESS:INIT

false OPEN-IMAGE
s" test/prim-cases.f" included
true FLOATS !
s" test/prim-float-cases.f" included
false FLOATS !
s" hb-x64-kernel-pure" TMP-PATH CLOSE-IMAGE

true OPEN-IMAGE
s" test/prim-cases.f" included
true FLOATS !
s" test/prim-float-cases.f" included
false FLOATS !
s" hb-x64-kernel-pure-negative" TMP-PATH CLOSE-IMAGE

false OPEN-IMAGE
FDOT-PIPE
FDOT-CASES
s" hb-x64-kernel-pure-fdot" TMP-PATH CLOSE-IMAGE

X64HARNESS:DISPOSE
T-REPORT

;using
;using
;using
;package
