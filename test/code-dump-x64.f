\ code-dump-x64.f - the live Intel code dump and its bounded byte decoder.
\ Needs a native x86-64 engine.

require src/lib/test/assert.f
require test/gate-common.f
require src/arch/x86-64/disasm.f
require src/habu/boot-cells.f
require src/habu/code-bytes.f
require src/compiler/native/dict.f
require src/lib/fmt.f
HB-TARGET-X86-64? [if] require tools/code-dump-x64.f [then]
require tools/code-dump-core.f
require src/lib/test/runner.f
require src/compiler/native/dict.f

package CODE-DUMP-X64-TEST
private

\ Independent x86 encodings: REX.W + SIB/displacement, scalar float,
\ immediate containing RET, relative branch and the one-byte return.
create MEM-CODE $48 c, $8B c, $44 c, $8D c, $F8 c,
create LEA-CODE $48 c, $8D c, $44 c, $8D c, $F8 c,
create FP-CODE $F2 c, $0F c, $10 c, $C1 c,
create FP-ADD $F2 c, $0F c, $58 c, $C1 c,
create FP-CVT $F2 c, $48 c, $0F c, $2A c, $C1 c,
create FP-FMA $C4 c, $42 c, $B1 c, $A9 c, $C2 c,
create IMM-CODE $48 c, $B8 c, $C3 c, 0 c, 0 c, 0 c, 0 c, 0 c, 0 c, 0 c,
create JMP-CODE $E9 c, $FB c, $FF c, $FF c, $FF c,
create RET-CODE $C3 c,
create TRAP-CODE $CC c,
create PUSHF-CODE $9C c,
create IRET-CODE $48 c, $CF c,
create SS-CODE $8C c, $D0 c,
create WORD-CODE $66 c, $41 c, $89 c, $C0 c,
create WORD-ALU $66 c, $81 c, $C0 c, $34 c, $12 c,
create BYTE-REX $40 c, $88 c, $E0 c,
create BYTE-LEGACY $88 c, $E0 c,
create LOCK-CODE $F0 c, $48 c, $0F c, $C1 c, $08 c,
create F3-CODE $F3 c, $0F c, $1E c, $FA c,
create MOVZX-BYTE $48 c, $0F c, $B6 c, $00 c,
create MOVZX-WORD $48 c, $0F c, $B7 c, $00 c,
create MEM-IMM $48 c, $C7 c, $00 c, $01 c, 0 c, 0 c, 0 c,
create MEM-UNARY $48 c, $F7 c, $10 c,
create MEM-ALU $48 c, $81 c, $00 c, $01 c, 0 c, 0 c, 0 c,
create MEM-FF $48 c, $FF c, $00 c,
create REX-BEFORE-66 $48 c, $66 c, $89 c, $C0 c,
create WORD-CWD $66 c, $99 c,
create REX-NOP $41 c, $90 c,
create BAD-MODRM $48 c, $8B c,
create BAD-SIB $48 c, $8B c, $04 c,
create BAD-IMM $48 c, $B8 c, $01 c,
create BAD-OP $0F c, $FF c,
create PALIGNR-CODE $66 c, $45 c, $0F c, $3A c, $0F c, $C7 c, $04 c,
create REP-MOVSB $F3 c, $A4 c,
create REP-STOSB $F3 c, $AA c,
create BARE-MOVSB $A4 c,
create FS-LOAD $64 c, $48 c, $8B c, $04 c, $25 c, 0 c, 0 c, 0 c, 0 c,
create FS-LOAD-R12 $64 c, $4C c, $8B c, $24 c, $25 c, $F8 c, $FF c, $FF c, $FF c,
create FS-ADD $64 c, $48 c, $03 c, $04 c, $25 c, 0 c, 0 c, 0 c, 0 c,
create FS-REG $64 c, $48 c, $8B c, $C1 c,

public
: DUMP-IMM ( -- n ) $C3 ;
: DUMP-EARLY ( n -- n ) dup 0= if drop 7 exit then drop 9 ;
\ DUMP-TAIL is marked `keep-call`, so the wrapper's call to it is a tail jump
\ rather than its steps copied in.
: DUMP-TAIL ( n -- n ) dup 0< if negate then ; keep-call
: DUMP-TAIL-WRAP ( n -- n ) DUMP-TAIL ;
: HALVES-CALL ( n -- n ) 1+ ; keep-call
: HALVES ( n n -- n ) {: s:n :}
   begin dup s > while 2 / repeat HALVES-CALL 1+ ;
: DUMP-ABS ( n -- n ) abs ;
: LESS ( n n -- bool ) < ;
: LESS-AT ( ^bool n n -- ) LESS swap ! ;
: LESS-ONLY ( n n -- bool ) LESS ;
: LESS-ONLY-AT ( ^bool n n -- ) LESS-ONLY swap ! ;
\ RE-CALL holds a call step to RE-CALLEE, which stays a call, and RE-IF a
\ branch step: a mention of either replays its steps.
: RE-CALLEE ( n -- n ) 3 * ; keep-call
: RE-CALL ( n -- n ) RE-CALLEE 1+ ;
: RE-CALL-USE ( n -- n ) RE-CALL 2 * ;
: RE-IF ( n -- n ) dup 0< if negate then ;
: RE-IF-USE ( n -- n ) RE-IF 3 + ;
4 TYPED-BUFFER DUMP-TB n
DYNAMIC-BUFFER DUMP-DB n
: DUMP-TB@ ( n -- n ) DUMP-TB @ ;
: DUMP-DB@ ( n -- n ) DUMP-DB @ ;
: GET ( ^t -- t ) @ ;
: GET-USE ( r ^r -- r ) GET f+ ;
: GET2 ( ^u -- u ) GET ;
: GET2-USE ( r ^r -- r ) GET2 f+ ;
: G3 ( t t t -- t t t )
   {: a b c :} c b a ;
: G3-USE ( r r r -- r ) G3 f+ f+ ;
: G3B ( u u u -- u u u ) G3 ;
: G3B-USE ( r r r -- r ) G3B f+ f+ ;
: W ( r t -- t r )
   {: a b :} b a ;
: W-N ( r n -- n r ) W ;
: W-R ( r r -- r r ) W ;
: ADVANCE ( ^n n -- n )
   {: a:^ bytes:n :}
   a @ {: at:n :} at bytes + a ! at ;
: ADVANCE-CALL ( ^n n -- n ) ADVANCE ;
: SUM-SQ-BEGIN ( r n -- r ) {: a:r n:n :}
   a a f* {: b:r :}
   0.0 n begin dup 0 > while  swap b f+ swap 1-  repeat drop ;
: SUM-SQ-DO ( r n -- r ) {: a:r n:n :}
   a a f* {: b:r :}
   0.0 n 0 ?do b f+ loop ;
: SUM-CAPTURED ( r n -- r ) {: b:r n:n :}
   [: 0.0 n 0 ?do b f+ loop ;] execute ;
: TOWARD ( r r r r -- r ) {: x:r y:r al:r be:r :}
   al 0.5 f<= if x al y x f- f* f+ else y be x y f- f* f+ then ;
: LERP ( ^r ^r r r -- ) {: a:^ b:^ al:r be:r :}
   4 0 ?do a i cells + @ b i cells + @ al be TOWARD a i cells + ! loop ;
8 TYPED-BUFFER LERP-CELLS r
: ATOMICS ( ^n ^u8 -- n )
   dup atomic-u32@ over atomic-u32!  fence
   drop dup atomic@ over atomic!
   1 over atomic-add drop
   0 1 rot atomic-cas ;
: MAG ( n -- n ) dup 0< if negate then ; keep-call
: MAG-ARMS ( n n -- n ) 0< if MAG else 1+ MAG then ;
: MAG-EXIT ( n n -- n ) 0< if MAG exit then 1+ ;
: MAG-MATCH ( option<n> -- n ) MATCH option none OF 42 MAG ENDOF some OF MAG ENDOF ;MATCH ;
: OPT-EXIT ( option<n> -- n ) MATCH option none OF 42 exit ENDOF some OF 1+ exit ENDOF ;MATCH ;
: NUL-EXIT ( nullable<n> -- n ) MATCH nullable none OF 5 exit ENDOF some OF @ exit ENDOF ;MATCH ;
: CASE-EXIT ( n -- n ) case 0 of 7 exit endof 1 of 8 exit endof drop 9 exit endcase ;
TYPED-VARIABLE NUL-CELL n
private

: CHECK-MEM ( -- )
   [: MEM-CODE 5 >str $1000 X64DIS:DIS1 5 T= ;] GE-CAPTURE-ACTION
   s" mov rax, qword ptr [rbp+rcx*4-8]" s" SIB address and REX width" GE-EXPECT-OUT-HAS
   GT-OUT$ type cr ;

: CHECK-MEM-WIDTH ( -- )
   [: MOVZX-BYTE 4 >str $1000 X64DIS:DIS1 4 T= ;] GE-CAPTURE-ACTION
   s" movzx rax, byte ptr [rax]" s" byte extension source" GE-EXPECT-OUT-HAS
   [: MOVZX-WORD 4 >str $1000 X64DIS:DIS1 4 T= ;] GE-CAPTURE-ACTION
   s" movzx rax, word ptr [rax]" s" word extension source" GE-EXPECT-OUT-HAS
   [: MEM-IMM 7 >str $1000 X64DIS:DIS1 7 T= ;] GE-CAPTURE-ACTION
   s" mov qword ptr [rax], 0x1" s" memory immediate width" GE-EXPECT-OUT-HAS
   [: MEM-UNARY 3 >str $1000 X64DIS:DIS1 3 T= ;] GE-CAPTURE-ACTION
   s" not qword ptr [rax]" s" memory unary width" GE-EXPECT-OUT-HAS
   [: MEM-ALU 7 >str $1000 X64DIS:DIS1 7 T= ;] GE-CAPTURE-ACTION
   s" add qword ptr [rax], 0x1" s" memory arithmetic width" GE-EXPECT-OUT-HAS
   [: MEM-FF 3 >str $1000 X64DIS:DIS1 3 T= ;] GE-CAPTURE-ACTION
   s" inc qword ptr [rax]" s" memory increment width" GE-EXPECT-OUT-HAS
   [: LEA-CODE 5 >str $1000 X64DIS:DIS1 5 T= ;] GE-CAPTURE-ACTION
   s" lea rax, [rbp+rcx*4-8]" s" address calculation has no memory width" GE-EXPECT-OUT-HAS ;

: CHECK-FP ( -- )
   [: FP-CODE 4 >str $2000 X64DIS:DIS1 4 T= ;] GE-CAPTURE-ACTION
   s" movsd xmm0, xmm1" s" scalar floating opcode" GE-EXPECT-OUT-HAS
   [: FP-ADD 4 >str $2000 X64DIS:DIS1 4 T= ;] GE-CAPTURE-ACTION
   s" addsd xmm0, xmm1" s" scalar floating arithmetic" GE-EXPECT-OUT-HAS
   [: FP-CVT 5 >str $2000 X64DIS:DIS1 5 T= ;] GE-CAPTURE-ACTION
   s" cvtsi2sd xmm0, rcx" s" scalar integer conversion" GE-EXPECT-OUT-HAS
   [: FP-FMA 5 >str $2000 X64DIS:DIS1 5 T= ;] GE-CAPTURE-ACTION
   s" vfmadd213sd xmm8, xmm9, xmm10" s" VEX prefix and its third register" GE-EXPECT-OUT-HAS
   [: PALIGNR-CODE 7 >str $2000 X64DIS:DIS1 7 T= ;] GE-CAPTURE-ACTION
   s" palignr xmm8, xmm15, 0x4" s" three-byte opcode and its immediate" GE-EXPECT-OUT-HAS ;

: CHECK-PREFIX ( -- )
   [: WORD-CODE 4 >str $2500 X64DIS:DIS1 4 T= ;] GE-CAPTURE-ACTION
   s" mov r8w, ax" s" 66 and REX select the 16-bit registers" GE-EXPECT-OUT-HAS
   [: WORD-ALU 5 >str $2500 X64DIS:DIS1 5 T= ;] GE-CAPTURE-ACTION
   s" add ax, 0x1234" s" 66 shortens the group immediate" GE-EXPECT-OUT-HAS
   [: BYTE-REX 3 >str $2500 X64DIS:DIS1 3 T= ;] GE-CAPTURE-ACTION
   s" mov al, spl" s" REX-only byte register" GE-EXPECT-OUT-HAS
   [: LOCK-CODE 5 >str $2500 X64DIS:DIS1 5 T= ;] GE-CAPTURE-ACTION
   s" lock xadd qword ptr [rax], rcx" s" lock prefix keeps its operand" GE-EXPECT-OUT-HAS
   [: F3-CODE 4 >str $2500 X64DIS:DIS1 4 T= ;] GE-CAPTURE-ACTION
   s" endbr64" s" F3 mandatory prefix" GE-EXPECT-OUT-HAS
   [: REX-BEFORE-66 4 >str $2500 X64DIS:DIS1 4 T= ;] GE-CAPTURE-ACTION
   s" mov ax, ax" s" legacy prefix cancels earlier REX" GE-EXPECT-OUT-HAS
   [: WORD-CWD 2 >str $2500 X64DIS:DIS1 2 T= ;] GE-CAPTURE-ACTION
   s" cwd" s" operand prefix selects word sign extension" GE-EXPECT-OUT-HAS
   [: REP-MOVSB 2 >str $2500 X64DIS:DIS1 2 T= ;] GE-CAPTURE-ACTION
   s" rep movsb" s" F3 repeats the byte copy" GE-EXPECT-OUT-HAS
   [: REP-STOSB 2 >str $2500 X64DIS:DIS1 2 T= ;] GE-CAPTURE-ACTION
   s" rep stosb" s" F3 repeats the byte store" GE-EXPECT-OUT-HAS
   [: FS-LOAD 9 >str $2500 X64DIS:DIS1 9 T= ;] GE-CAPTURE-ACTION
   s" mov rax, qword ptr fs:[0]" s" fs: load from an absolute disp32" GE-EXPECT-OUT-HAS
   [: FS-LOAD-R12 9 >str $2500 X64DIS:DIS1 9 T= ;] GE-CAPTURE-ACTION
   s" mov r12, qword ptr fs:[-8]" s" fs: load into a REX register" GE-EXPECT-OUT-HAS ;

: CHECK-IMM ( -- )
   [: IMM-CODE 10 >str $3000 X64DIS:DIS1 10 T= ;] GE-CAPTURE-ACTION
   s" mov rax, 0xc3" s" RET byte stays inside immediate" GE-EXPECT-OUT-HAS ;

: CHECK-CONTROL ( -- )
   [: JMP-CODE 5 >str $4000 X64DIS:DIS1 5 T= ;] GE-CAPTURE-ACTION
   s" jmp 0x4000" s" rel target uses PC after instruction" GE-EXPECT-OUT-HAS
   [: RET-CODE 1 >str $5000 X64DIS:DIS1 1 T= ;] GE-CAPTURE-ACTION
   s" ret" s" one-byte return" GE-EXPECT-OUT-HAS
   [: TRAP-CODE 1 >str $5000 X64DIS:DIS1 1 T= ;] GE-CAPTURE-ACTION
   s" int3" s" slot padding after code" GE-EXPECT-OUT-HAS
   [: PUSHF-CODE 1 >str $5000 X64DIS:DIS1 1 T= ;] GE-CAPTURE-ACTION
   s" pushfq" s" flags pushed for a serializing iretq" GE-EXPECT-OUT-HAS
   [: IRET-CODE 2 >str $5000 X64DIS:DIS1 2 T= ;] GE-CAPTURE-ACTION
   s" iretq" s" REX.W return from a serializing frame" GE-EXPECT-OUT-HAS
   [: SS-CODE 2 >str $5000 X64DIS:DIS1 2 T= ;] GE-CAPTURE-ACTION
   s" mov eax, ss" s" stack segment read" GE-EXPECT-OUT-HAS ;

: CHECK-REJECTIONS ( -- )
   [: BAD-MODRM 2 >str $6000 X64DIS:DIS1 drop ;] X64DIS:E-TRUNCATED TTHROWSQ
   [: BAD-SIB 3 >str $6000 X64DIS:DIS1 drop ;] X64DIS:E-TRUNCATED TTHROWSQ
   [: BAD-IMM 3 >str $6000 X64DIS:DIS1 drop ;] X64DIS:E-TRUNCATED TTHROWSQ
   [: BYTE-LEGACY 2 >str $6000 X64DIS:DIS1 drop ;] X64DIS:E-UNKNOWN TTHROWSQ
   [: REX-NOP 2 >str $6000 X64DIS:DIS1 drop ;] X64DIS:E-UNKNOWN TTHROWSQ
   [: BAD-OP 2 >str $6000 X64DIS:DIS1 drop ;] X64DIS:E-UNKNOWN TTHROWSQ
   [: BARE-MOVSB 1 >str $6000 X64DIS:DIS1 drop ;] X64DIS:E-UNKNOWN TTHROWSQ
   [: FS-ADD 9 >str $6000 X64DIS:DIS1 drop ;] X64DIS:E-UNKNOWN TTHROWSQ
   [: FS-REG 4 >str $6000 X64DIS:DIS1 drop ;] X64DIS:E-UNKNOWN TTHROWSQ ;

\ A buffer element access lowers in its caller: the stride's shift, no call.
: CHECK-ELEMENTS ( -- )
   [: s" DUMP-TB@" CODE-DUMP:FIND-XT CODE-DUMP:DECODE ;] GE-CAPTURE-ACTION
   s" typed element access" GE-EXPECT-OK
   s" shl rcx, 0x3" s" typed element stride" GE-EXPECT-OUT-HAS
   s" call" s" typed element without a call" GE-EXPECT-OUT-LACKS
   [: s" DUMP-DB@" CODE-DUMP:FIND-XT CODE-DUMP:DECODE ;] GE-CAPTURE-ACTION
   s" movable element access" GE-EXPECT-OK
   s" shl rcx, 0x3" s" movable element stride" GE-EXPECT-OUT-HAS
   s" call" s" movable element without a call" GE-EXPECT-OUT-LACKS ;

\ `abs` lowers inline as `dup negate max`, not as a call or a tail branch to
\ `abs`, which would hold no `neg`.
: CHECK-ABS ( -- )
   [: s" DUMP-ABS" CODE-DUMP:FIND-XT CODE-DUMP:DECODE ;] GE-CAPTURE-ACTION
   s" abs" GE-EXPECT-OK
   s" neg r" s" abs negates" GE-EXPECT-OUT-HAS
   s" cmovl r" s" abs takes the larger" GE-EXPECT-OUT-HAS
   s" call" s" abs without a call" GE-EXPECT-OUT-LACKS ;

\ A copy word ending in a compare no branch takes lowers in its caller, the
\ flag made in place, and so does a word that only mentions it.
: CHECK-FLAG-LEFT ( -- )
   [: s" LESS-AT" CODE-DUMP:FIND-XT CODE-DUMP:DECODE ;] GE-CAPTURE-ACTION
   s" flag left" GE-EXPECT-OK
   s" cmp r" s" flag left in place" GE-EXPECT-OUT-HAS
   s" call" s" flag left without a call" GE-EXPECT-OUT-LACKS
   [: s" LESS-ONLY-AT" CODE-DUMP:FIND-XT CODE-DUMP:DECODE ;] GE-CAPTURE-ACTION
   s" flag left through a mention" GE-EXPECT-OK
   s" cmp r" s" flag left through a mention in place" GE-EXPECT-OUT-HAS
   s" call" s" flag left through a mention without a call" GE-EXPECT-OUT-LACKS ;

\ n's lowercase hex digits, as the decoder prints an address.
: HEX+ ( n -- ) {: v:n :}
   v 16 >= if v 4 rshift RECURSE then
   v $F and {: d:n :}
   d 10 < if [char] 0 d + else [char] a 10 - d + then SB-APPEND-C ;

\ The text of a call to the word named s, which the test defines, as the
\ decoder prints it: a call enters its body, unit 1 (src/habu/t0.f CALL-ENTRY).
: CALL-TO$ ( str -- str )
   XREF-FIND MATCH nullable
      none OF s" code-dump-x64: a word the test defines is missing" EXIT-STATUS:FAILURE die ENDOF
      some OF NDICT:UNITS-AT 0 NDICT:UNIT-START ENDOF
   ;MATCH {: at:n :}
   SB-RESET s" call 0x" SB-APPEND  at HEX+  SB$ ;

\ A mention of a copy word holding a call step replays it: its one call goes
\ straight to its callee. One holding an `if` replays its branch and `negate`
\ in place, with no call.
: CHECK-REPLAYS ( -- )
   5 RE-CALL-USE 32 T=  -3 RE-IF-USE 6 T=  4 RE-IF-USE 7 T=
   [: s" RE-CALL-USE" CODE-DUMP:FIND-XT CODE-DUMP:DECODE ;] GE-CAPTURE-ACTION
   s" call step" GE-EXPECT-OK
   s" CODE-DUMP-X64-TEST:RE-CALLEE" CALL-TO$ s" call step calls its callee" GE-EXPECT-OUT-HAS
   GT-OUT$ s" call " STR:COUNT-SUB 1 <> if s" call step makes one call" GE-FAIL then
   [: s" RE-IF-USE" CODE-DUMP:FIND-XT CODE-DUMP:DECODE ;] GE-CAPTURE-ACTION
   s" branch step" GE-EXPECT-OK
   s" neg r" s" branch step's arm in place" GE-EXPECT-OUT-HAS
   s" call" s" branch step without a call" GE-EXPECT-OUT-LACKS ;

\ The atomics lower in their caller, as the kernel's bodies: no call. A plain
\ mov loads, so only the stores, the locked updates and the fence show.
: CHECK-ATOMICS ( -- )
   [: s" ATOMICS" CODE-DUMP:FIND-XT CODE-DUMP:DECODE ;] GE-CAPTURE-ACTION
   s" atomics" GE-EXPECT-OK
   s" xchg qword ptr" s" atomic! in xchg" GE-EXPECT-OUT-HAS
   s" xchg dword ptr" s" atomic-u32! in xchg" GE-EXPECT-OUT-HAS
   s" lock xadd" s" atomic-add in lock xadd" GE-EXPECT-OUT-HAS
   s" lock cmpxchg" s" atomic-cas in lock cmpxchg" GE-EXPECT-OUT-HAS
   s" mfence" s" fence in mfence" GE-EXPECT-OUT-HAS
   s" call" s" atomics without a call" GE-EXPECT-OUT-LACKS ;

\ The code of the word named s loads an xmm register and moves none into one.
: FLOAT-LOAD ( str str -- ) {: s:str what:str :}
   [: s CODE-DUMP:FIND-XT CODE-DUMP:DECODE ;] GE-CAPTURE-ACTION
   what GE-EXPECT-OK
   s" movsd xmm" what GE-EXPECT-OUT-HAS
   s" movq" what GE-EXPECT-OUT-LACKS ;

\ The code of the word named s moves no cell between register classes.
: NO-MOVE ( str str -- ) {: s:str what:str :}
   [: s CODE-DUMP:FIND-XT CODE-DUMP:DECODE ;] GE-CAPTURE-ACTION
   what GE-EXPECT-OK
   s" movq" what GE-EXPECT-OUT-LACKS ;

variable REG-MOVES

\ A line that moves one general register into another, `mov r.., r..`.
: COUNT-MOVE ( str -- ) {: l:str :}
   l s" mov r" STR:CONTAINS?  l s" , r" STR:CONTAINS?  and
   if 1 REG-MOVES +! then ;

\ The code of the word named s keeps no frame and copies no register.
: IN-PLACE ( str str -- ) {: s:str what:str :}
   [: s CODE-DUMP:FIND-XT CODE-DUMP:DECODE ;] GE-CAPTURE-ACTION
   what GE-EXPECT-OK
   s" rsp" what GE-EXPECT-OUT-LACKS
   0 REG-MOVES !
   GT-OUT$ 10 [: COUNT-MOVE ;] STR:EACH-SPLIT
   REG-MOVES @ 0 <> if what GE-FAIL then ;

\ The record of the word named s, which the test defines, and its units.
: UNITS-OF ( str -- ^n n ) {: s:str :}
   s XREF-FIND MATCH nullable
      none OF s" code-dump-x64: a word the test defines is missing" EXIT-STATUS:FAILURE die ENDOF
      some OF ENDOF
   ;MATCH {: rec:^ :}
   rec NDICT:UNITS-AT {: u:n :}
   u NDICT:UNIT-SHAPE or 0= if
      s" code-dump-x64: a word the test defines has no entry unit" EXIT-STATUS:FAILURE die
   then
   rec u ;

\ The body unit of the word named s decoded: the unit its entry unit enters
\ with the top cells in registers.
: DUMP-BODY ( str -- )
   UNITS-OF {: rec:^ u:n :}
   u 0 NDICT:UNIT-START {: at:n :}
   u NDICT:UNITS-MORE 1 > if u 1 NDICT:UNIT-START else rec XREF-START rec XREF-CODE-BYTES + then
   {: stop:n :}
   at  stop at -  CODE-BYTES:AT {: code:str :}
   0 begin dup code STR:LEN < while
      {: off:n :}
      at off + FMT:.INT s" : " type
      code STR:DATA off +  code STR:LEN off -  >str  at off +  DUMP-DECODE:STEP cr
      off +
   repeat drop ;

32 constant JMP-CAP
create JMP-TEXT JMP-CAP allot

\ The decoder's line for a jump to the body unit of the word named s, where a
\ tail branch lands: every word's code starts with a jump to its own body, so
\ only the callee's address tells a tail branch.
: JMP-TO ( str -- str )
   UNITS-OF nip 0 NDICT:UNIT-START {: at:n :}
   SB-RESET  s" jmp 0x" SB-APPEND  at FMT:SB-HEX  s\" \n" SB-APPEND  SB$ {: t:str :}
   t STR:LEN JMP-CAP min {: len:n :}
   len 0 ?do  t STR:DATA i + c@ STR:ASCII-LOWER  JMP-TEXT i + c!  loop
   JMP-TEXT len >str ;

\ The dump holds want exactly n times.
: OUT-COUNT ( str n str -- ) {: want:str n:n label:str :}
   GT-OUT$ want STR:COUNT-SUB n <> if label GE-FAIL then ;

\ The code of the word named s, which the test defines.
: START-OF ( str -- n )
   XREF-FIND MATCH nullable
      none OF s" code-dump-x64: a word the test defines is missing" EXIT-STATUS:FAILURE die ENDOF
      some OF XREF-START ENDOF
   ;MATCH ;

: CHECK-LIVE ( -- )
   [: s" DUMP-IMM" CODE-DUMP:FIND-XT CODE-DUMP:DECODE ;] GE-CAPTURE-ACTION
   s" live copy word" GE-EXPECT-OK
   s" mov" s" live compiled immediate" GE-EXPECT-OUT-HAS
   s" ret" s" live compiled return" GE-EXPECT-OUT-HAS
   [: s" DUMP-EARLY" CODE-DUMP:FIND-XT CODE-DUMP:DECODE ;] GE-CAPTURE-ACTION
   s" 0x9" s" instructions after early return" GE-EXPECT-OUT-HAS
   [: s" DUMP-TAIL-WRAP" CODE-DUMP:FIND-XT CODE-DUMP:DECODE ;] GE-CAPTURE-ACTION
   s" CODE-DUMP-X64-TEST:DUMP-TAIL" JMP-TO s" complete tail branch" GE-EXPECT-OUT-HAS
   [: s" CODE-DUMP-X64-ALIAS:DUMP-IMM" START-OF CODE-DUMP:DECODE ;]
      GE-CAPTURE-ACTION
   s" mov" s" exported alias shares the original code" GE-EXPECT-OUT-HAS
   \ A generic word's `@` at `r`, through a second generic word too.
   s" GET-USE" s" generic float fetch" FLOAT-LOAD
   s" GET2-USE" s" twice generic float fetch" FLOAT-LOAD
   \ Generic locals at `r` bind in xmm registers; one at `n` in a general
   \ register, which alone the decoder shows as a `qword ptr`.
   s" G3-USE" s" generic float locals" NO-MOVE
   s" G3B-USE" s" twice generic float locals" NO-MOVE
   s" W-N" s" generic local at n" NO-MOVE
   s" qword ptr" s" generic local at n in a general register" GE-EXPECT-OUT-HAS
   s" W-R" s" generic local at r" NO-MOVE
   s" qword ptr" s" generic local at r in xmm" GE-EXPECT-OUT-LACKS
   \ A local read again after `local other +` keeps its register: the
   \ sum goes over the other operand, replayed too.
   s" ADVANCE" s" local read again" IN-PLACE
   s" ADVANCE-CALL" s" replayed local read again" IN-PLACE
   s" add r" s" replayed local read again, copied in" GE-EXPECT-OUT-HAS ;

\ A division by a literal lowers inline, so a loop holding only it calls
\ nothing: its head keeps the local the loop reads in a register, and no turn
\ loads it from the frame.
: CHECK-LIT-DIVISOR ( -- )
   7 1 HALVES 3 T=  -4 1 HALVES -2 T=
   [: s" HALVES" CODE-DUMP:FIND-XT CODE-DUMP:DECODE ;] GE-CAPTURE-ACTION
   s" literal divisor in a loop" GE-EXPECT-OK
   s" sar" s" literal divisor in a loop shifts" GE-EXPECT-OUT-HAS
   s" [rsp" s" literal divisor in a loop keeps its local in a register"
   GE-EXPECT-OUT-LACKS ;

\ A call nothing follows on its path is a tail branch, inside an arm too: an
\ arm ending at `else`, `then` or `exit` makes no call, and a word whose only
\ calls are tail branches makes no frame.
: CHECK-TAIL-BY-PATH ( -- )
   -5 -1 MAG-ARMS 5 T=  -5 1 MAG-ARMS 4 T=
   -5 -1 MAG-EXIT 5 T=  -5 1 MAG-EXIT -4 T=
   [: s" CODE-DUMP-X64-TEST:MAG-ARMS" DUMP-BODY ;] GE-CAPTURE-ACTION
   s" tail calls in both arms" GE-EXPECT-OK
   s" CODE-DUMP-X64-TEST:MAG" JMP-TO 2 s" tail calls in both arms branch to the callee" OUT-COUNT
   s" call" s" tail calls in both arms make no call" GE-EXPECT-OUT-LACKS
   s" rbp" s" tail calls in both arms make no frame" GE-EXPECT-OUT-LACKS
   [: s" CODE-DUMP-X64-TEST:MAG-EXIT" DUMP-BODY ;] GE-CAPTURE-ACTION
   s" tail call before exit" GE-EXPECT-OK
   s" CODE-DUMP-X64-TEST:MAG" JMP-TO 1 s" tail call before exit branches to the callee" OUT-COUNT
   s" call" s" tail call before exit makes no call" GE-EXPECT-OUT-LACKS
   s" ret" 1 s" tail call before exit leaves one return" OUT-COUNT ;

\ A case or MATCH none of whose arms ends live is followed by no return: one
\ whose arms all tail-call returns nowhere, and one whose arms all `exit` once
\ per arm.
: CHECK-DEAD-CLOSE ( -- )
   OPTION:NONE MAG-MATCH 42 T=  -5 OPTION:SOME MAG-MATCH 5 T=
   OPTION:NONE OPT-EXIT 42 T=  6 OPTION:SOME OPT-EXIT 7 T=
   11 NUL-CELL !
   NULLABLE:NONE NUL-EXIT 5 T=  NUL-CELL NULLABLE:SOME NUL-EXIT 11 T=
   0 CASE-EXIT 7 T=  1 CASE-EXIT 8 T=  2 CASE-EXIT 9 T=
   [: s" CODE-DUMP-X64-TEST:MAG-MATCH" DUMP-BODY ;] GE-CAPTURE-ACTION
   s" MATCH arms tail-call" GE-EXPECT-OK
   s" CODE-DUMP-X64-TEST:MAG" JMP-TO 2 s" MATCH arms tail-call the callee" OUT-COUNT
   s" call" s" MATCH arms tail-call and make no call" GE-EXPECT-OUT-LACKS
   s" ret" 0 s" MATCH arms tail-call and leave no return" OUT-COUNT
   [: s" CODE-DUMP-X64-TEST:OPT-EXIT" DUMP-BODY ;] GE-CAPTURE-ACTION
   s" MATCH arms exit" GE-EXPECT-OK
   s" ret" 2 s" MATCH arms exit, one return each" OUT-COUNT
   [: s" CODE-DUMP-X64-TEST:NUL-EXIT" DUMP-BODY ;] GE-CAPTURE-ACTION
   s" niche MATCH arms exit" GE-EXPECT-OK
   s" ret" 2 s" niche MATCH arms exit, one return each" OUT-COUNT
   [: s" CODE-DUMP-X64-TEST:CASE-EXIT" DUMP-BODY ;] GE-CAPTURE-ACTION
   s" case arms exit" GE-EXPECT-OK
   s" ret" 3 s" case arms exit, one return each" OUT-COUNT ;

variable FLOAT-LOADS

\ A line that loads an xmm register from memory based at reg, `movsd xmm..,
\ [reg..]`.
: COUNT-FLOAT-LOAD ( str str -- ) {: reg:str l:str :}
   l s" movsd xmm" STR:CONTAINS?  l reg STR:CONTAINS?  and
   if 1 FLOAT-LOADS +! then ;

\ The code of the word named s loads an xmm register n times from memory
\ based at reg.
: FLOAT-LOADS-AT ( str str n str -- ) {: s:str reg:str n:n what:str :}
   [: s CODE-DUMP:FIND-XT CODE-DUMP:DECODE ;] GE-CAPTURE-ACTION
   what GE-EXPECT-OK
   0 FLOAT-LOADS !
   GT-OUT$ 10 [: reg swap COUNT-FLOAT-LOAD ;] STR:EACH-SPLIT
   FLOAT-LOADS @ n <> if what GE-FAIL then ;

\ A float local a loop that calls nothing reads stays in its xmm register: no
\ turn loads it from its frame slot, in a `begin` loop and in a `do` loop. A
\ reading quotation's captured float local such a loop adds is loaded into an
\ xmm register once, through the record, and crosses from no general register.
: CHECK-FLOAT-HEAD ( -- )
   1.5 4 SUM-SQ-BEGIN 9.0 f= TTRUE  1.5 4 SUM-SQ-DO 9.0 f= TTRUE
   1.5 4 SUM-CAPTURED 6.0 f= TTRUE
   s" SUM-SQ-BEGIN" s" [rsp" 0 s" float local in a begin loop stays in xmm"
   FLOAT-LOADS-AT
   s" SUM-SQ-DO" s" [rsp" 0 s" float local in a do loop stays in xmm"
   FLOAT-LOADS-AT
   s" SUM-CAPTURED" s" [rax" 1 s" captured float local loads into xmm once"
   FLOAT-LOADS-AT
   s" movq" s" captured float local does not cross" GE-EXPECT-OUT-LACKS ;

\ LERP-CELLS holds 1.0 to 8.0.
: LERP-FILL ( -- ) 8 0 ?do  i 1+ s>f  i LERP-CELLS !  loop ;

\ LERP's float locals, which the call-free loop's replayed TOWARD binds to its
\ own float locals, stay in xmm registers across the loop, which loads no frame
\ slot.
: CHECK-FLOAT-REPLAYED ( -- )
   LERP-FILL  0 LERP-CELLS  4 LERP-CELLS  0.25 0.75 LERP
   0 LERP-CELLS @ 2.0 f= TTRUE  3 LERP-CELLS @ 5.0 f= TTRUE
   LERP-FILL  0 LERP-CELLS  4 LERP-CELLS  0.75 0.25 LERP
   0 LERP-CELLS @ 4.0 f= TTRUE  3 LERP-CELLS @ 7.0 f= TTRUE
   [: s" LERP" CODE-DUMP:FIND-XT CODE-DUMP:DECODE ;] GE-CAPTURE-ACTION
   s" float locals a replay binds in a loop" GE-EXPECT-OK
   s" , [rsp" s" float locals a replay binds in a loop load no slot into xmm"
   GE-EXPECT-OUT-LACKS
   s" , qword ptr [rsp" s" float locals a replay binds in a loop load no slot"
   GE-EXPECT-OUT-LACKS ;

\ A kernel record lies in the engine's text, below the code area.
: KERNEL-REC? ( ^n -- bool ) {: rec:^ :}
   rec XREF-RETIRED? if false exit then
   rec XREF-WORDLIST BOOT:NAMESPACE-WL = if false exit then
   rec XREF-CODE-BYTES 0 > rec XREF-START CODE:START < and ;

: REC-BYTES ( ^n -- str ) {: rec:^ :}
   rec XREF-START rec XREF-CODE-BYTES CODE-BYTES:AT ;

\ The offset of the instruction SPAN-ALL decodes, kept when SPAN throws.
variable SPAN-AT

: SPAN-ALL ( str -- ) {: s:str :}
   0 begin dup s STR:LEN < while
      {: off:n :}
      off SPAN-AT !
      s STR:DATA off + s STR:LEN off - >str X64DIS:SPAN drop off +
   repeat drop ;

: REC-DECODES? ( ^n -- bool ) {: rec:^ :}
   [: rec REC-BYTES SPAN-ALL ;] catch 0= ;

\ The record's name, the offset where decoding stops and the bytes there, at
\ most an instruction's 15.
: UNDECODED$ ( ^n -- str ) {: rec:^ :}
   rec REC-BYTES {: s:str :}
   SB-RESET rec XREF-NAME$ SB-APPEND s"  +" SB-APPEND
   SPAN-AT @ FMT:INT$ SB-APPEND s" : " SB-APPEND
   s STR:LEN SPAN-AT @ - 15 min 0 ?do
      s STR:DATA SPAN-AT @ + i + c@ 2 FMT:HEX-WIDTH$ SB-APPEND
   loop
   SB$ ;

\ The first kernel record whose bytes are not all instructions, empty when
\ every one decodes: data inside a record does not.
: FIRST-UNDECODED ( -- str )
   ndict@ 0 ?do
      i XREF-REC {: rec:^ :}
      rec KERNEL-REC? if
         rec REC-DECODES? 0= if rec UNDECODED$ unloop exit then
      then
   loop
   s" " ;

: CHECK-RECORDS ( -- )
   FIRST-UNDECODED s" " T$= ;

\ Whether copy word rec's steps hold a step of code op.
: HOLDS? ( ^n n -- bool ) {: rec:^ op:n :}
   rec NDICT:COPY-STEPS {: s:str :}
   0 begin dup s STR:LEN < while
      s swap NDICT:STEP-NEXT {: code:n v:n next:n :}
      code op = if true exit then
      next
   repeat drop false ;

\ Whether the engine's image lays a kernel word as a copy word whose steps
\ hold a step of code op.
: LAID? ( n -- bool ) {: op:n :}
   ndict@ 0 ?do
      i XREF-REC {: rec:^ :}
      rec KERNEL-REC? if
         rec NDICT:COPY? if  rec op HOLDS? if true unloop exit then  then
      then
   loop false ;

\ The engine's image lays a word holding a call or branch step as a copy
\ word, with its steps.
: CHECK-LAID ( -- )
   s" the image lays a copy word holding a call step" T-LABEL
   NDICT:STEP-CALL LAID? TTRUE
   s" the image lays a copy word holding a branch step" T-LABEL
   NDICT:STEP-IF LAID? TTRUE ;

public
: RUN ( -- )
   T-RESET
   s" code-dump-x64" GT-START
   GE-HB-RESET
   CHECK-MEM CHECK-MEM-WIDTH CHECK-FP CHECK-PREFIX CHECK-IMM CHECK-CONTROL
   CHECK-REJECTIONS CHECK-LIVE CHECK-ELEMENTS CHECK-ABS CHECK-FLAG-LEFT
   CHECK-REPLAYS CHECK-ATOMICS CHECK-LIT-DIVISOR CHECK-TAIL-BY-PATH
   CHECK-DEAD-CLOSE CHECK-FLOAT-HEAD CHECK-FLOAT-REPLAYED CHECK-RECORDS
   CHECK-LAID
   GT-CLEANUP
   T-REPORT ;
;package

package CODE-DUMP-X64-ALIAS
public
EXPORT CODE-DUMP-X64-TEST:DUMP-IMM
;package

package CODE-DUMP-X64-TEST
public
RUN
;package
