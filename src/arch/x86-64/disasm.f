\ disasm.f - bounded decoder for the Intel instructions Habu emits.
\ DIS1 receives the remaining bytes of one recorded code span and its live PC
\ and prints the instruction; SPAN decodes the same way and prints nothing.
\ DRIP is the offset of a rip-relative operand's disp32 (0: none), DREL a
\ call's or jmp's distance from the byte after it.

require src/lib/fmt.f

package X64DIS
public
-9510 constant E-FIRST
-9519 constant E-LAST
-9510 constant E-TRUNCATED
-9511 constant E-UNKNOWN
-9512 constant E-LENGTH

\ What an instruction does with its own address: nothing; names an operand by
\ the disp32 at offset disp; calls or jumps to the byte delta past the one
\ after it; or another use (a jcc, call r/m).
ENUM pc-use
   VARIANT none ;VARIANT
   VARIANT operand FIELD disp n ;VARIANT
   VARIANT call FIELD delta n ;VARIANT
   VARIANT jump FIELD delta n ;VARIANT
   VARIANT other ;VARIANT
;ENUM

private

TYPED-VARIABLE DA ^u8
variable DU  variable DI  variable DPC
variable DREX  variable D-HASREX  variable DPFX  variable DLOCK  variable DOP
variable DMOD  variable DREG  variable DRM  variable DBASE  variable DINDEX
variable DSCALE  variable DDISP  variable DRIP  variable DREL
variable DQUIET  variable DSEG

: OUT ( str -- ) {: s:str :}
   DQUIET @ if exit then  s type ;

: CHAR-OUT ( n -- ) {: c:n :}
   DQUIET @ if exit then  c emit ;

: GAP ( -- )
   s"  " OUT ;

: INT-OUT ( n -- ) {: n:n :}
   DQUIET @ if exit then  n FMT:.INT ;

: HEX-DIGIT ( n -- )
   dup 10 < if [char] 0 + else 10 - [char] a + then CHAR-OUT ;

: HEX-FIXED ( n -- ) {: v:n :}
   16 0 ?do v 60 i 4 * - rshift $F and HEX-DIGIT loop ;

: HEX-N ( n -- )
   dup 0 < if HEX-FIXED exit then
   dup 16 >= if dup 4 rshift RECURSE then
   $F and HEX-DIGIT ;

: HEX. ( n -- ) s" 0x" OUT HEX-N ;

: REJECT ( n str -- ) {: code:n msg:str :}
   DQUIET @ 0= if
      s" x64dis: " OUT msg OUT s"  at " OUT
      DPC @ HEX. cr
   then
   code throw ;

: TRUNC ( -- ) E-TRUNCATED s" truncated instruction" REJECT ;
: UNKNOWN ( -- ) E-UNKNOWN s" unknown instruction" REJECT ;
: LONG ( -- ) E-LENGTH s" instruction exceeds 15 bytes" REJECT ;

: NEXT ( -- n )
   DI @ DU @ >= if TRUNC then
   DI @ 15 >= if LONG then
   DA @ DI @ + c@ DI @ 1+ DI ! ;

: IMM ( n -- n ) {: bytes:n :}
   0 bytes 0 ?do NEXT i 8 * lshift or loop ;

: SIGNED ( n n -- n ) {: value:n bits:n :}
   value 1 bits 1- lshift and 0<> if value 1 bits lshift - exit then value ;

: S8 ( -- n ) NEXT 8 SIGNED ;
: S16 ( -- n ) 2 IMM 16 SIGNED ;
: S32 ( -- n ) 4 IMM 32 SIGNED ;

: REX-W? ( -- bool ) DREX @ 8 and 0<> ;
: REX-R ( -- n ) DREX @ 4 and 0<> if 8 else 0 then ;
: REX-X ( -- n ) DREX @ 2 and 0<> if 8 else 0 then ;
: REX-B ( -- n ) DREX @ 1 and 0<> if 8 else 0 then ;

: PREFIX? ( n -- bool ) {: c:n :}
   c $66 = c $F2 = or c $F3 = or c $F0 = or c $64 = or
   c $40 >= c $4F <= and or ;

: PREFIXES ( -- )
   begin DI @ DU @ < if DA @ DI @ + c@ PREFIX? else false then while
      NEXT {: c:n :}
      c $40 >= c $4F <= and 0= if 0 DREX ! 0 D-HASREX ! then
      c $F0 = if 1 DLOCK ! else
      c $64 = if c DSEG ! else
      c $66 = c $F2 = or c $F3 = or if c DPFX ! else
         c $F and DREX ! 1 D-HASREX ! then then then
   repeat ;

\ 0Fxx reads $1xx, 0F38xx $2xx and 0F3Axx $3xx.
: ESCAPED-OPCODE ( -- n )
   NEXT {: op:n :}
   op $38 = if NEXT $200 or exit then
   op $3A = if NEXT $300 or exit then
   op $100 or ;

: OPCODE ( -- )
   NEXT dup $0F = if drop ESCAPED-OPCODE then DOP ! ;

: WIDTH ( -- n )
   REX-W? if 64 exit then
   DPFX @ $66 = if 16 exit then 32 ;

: MODRM ( -- )
   NEXT {: modrm:n :}
   modrm 6 rshift DMOD !
   modrm 3 rshift 7 and REX-R + DREG !
   modrm 7 and {: rm:n :}
   rm REX-B + DRM !
   -1 DBASE !  -1 DINDEX !  1 DSCALE !  0 DDISP !  0 DRIP !
   DMOD @ 3 = if exit then
   rm 4 = if
      NEXT {: sib:n :}
      sib 6 rshift 1 swap lshift DSCALE !
      sib 3 rshift 7 and {: ix:n :}
      ix 4 <> REX-X 0<> or if ix REX-X + DINDEX ! then
      sib 7 and {: base:n :}
      DMOD @ 0= base 5 = and if 4 IMM 32 SIGNED DDISP !
      else base REX-B + DBASE ! then
   else
      DMOD @ 0= rm 5 = and if DI @ DRIP ! 4 IMM 32 SIGNED DDISP !
      else rm REX-B + DBASE ! then
   then
   DMOD @ 1 = if S8 DDISP ! then
   DMOD @ 2 = if S32 DDISP ! then ;

: R64$ ( n -- str )
   case
      0 of s" rax" endof  1 of s" rcx" endof
      2 of s" rdx" endof  3 of s" rbx" endof
      4 of s" rsp" endof  5 of s" rbp" endof
      6 of s" rsi" endof  7 of s" rdi" endof
      8 of s" r8" endof   9 of s" r9" endof
     10 of s" r10" endof 11 of s" r11" endof
     12 of s" r12" endof 13 of s" r13" endof
     14 of s" r14" endof 15 of s" r15" endof
      UNKNOWN
   endcase ;

: R32$ ( n -- str )
   case
      0 of s" eax" endof  1 of s" ecx" endof
      2 of s" edx" endof  3 of s" ebx" endof
      4 of s" esp" endof  5 of s" ebp" endof
      6 of s" esi" endof  7 of s" edi" endof
      8 of s" r8d" endof  9 of s" r9d" endof
     10 of s" r10d" endof 11 of s" r11d" endof
     12 of s" r12d" endof 13 of s" r13d" endof
     14 of s" r14d" endof 15 of s" r15d" endof
      UNKNOWN
   endcase ;

: R16$ ( n -- str )
   case
      0 of s" ax" endof  1 of s" cx" endof
      2 of s" dx" endof  3 of s" bx" endof
      4 of s" sp" endof  5 of s" bp" endof
      6 of s" si" endof  7 of s" di" endof
      8 of s" r8w" endof  9 of s" r9w" endof
     10 of s" r10w" endof 11 of s" r11w" endof
     12 of s" r12w" endof 13 of s" r13w" endof
     14 of s" r14w" endof 15 of s" r15w" endof
      UNKNOWN
   endcase ;

: R8$ ( n -- str )
   case
      0 of s" al" endof  1 of s" cl" endof
      2 of s" dl" endof  3 of s" bl" endof
      4 of s" spl" endof 5 of s" bpl" endof
      6 of s" sil" endof 7 of s" dil" endof
      8 of s" r8b" endof  9 of s" r9b" endof
     10 of s" r10b" endof 11 of s" r11b" endof
     12 of s" r12b" endof 13 of s" r13b" endof
     14 of s" r14b" endof 15 of s" r15b" endof
      UNKNOWN
   endcase ;

: BYTE-REG-CHECK ( n -- )
   dup 4 >= swap 7 <= and D-HASREX @ 0= and if UNKNOWN then ;

: REG. ( n n -- ) {: reg:n width:n :}
   width 64 = if reg R64$ OUT exit then
   width 32 = if reg R32$ OUT exit then
   width 16 = if reg R16$ OUT exit then
   reg BYTE-REG-CHECK
   reg R8$ OUT ;

: XMM. ( n -- ) s" xmm" OUT INT-OUT ;

: MEM. ( -- )
   DSEG @ 0<> if s" fs:" OUT then
   [char] [ CHAR-OUT
   DRIP @ if s" rip" OUT else
      DBASE @ 0 >= if DBASE @ 64 REG. then
   then
   DINDEX @ 0 >= if
      DBASE @ 0 >= DRIP @ 0<> or if [char] + CHAR-OUT then
      DINDEX @ 64 REG.
      DSCALE @ 1 <> if [char] * CHAR-OUT DSCALE @ INT-OUT then
   then
   DDISP @ dup 0<> DBASE @ 0 < DINDEX @ 0 < and DRIP @ 0= and or if
      dup 0 < if [char] - CHAR-OUT negate else
         DBASE @ 0 >= DRIP @ 0<> or DINDEX @ 0 >= or if [char] + CHAR-OUT then
      then
      INT-OUT
   else drop then
   [char] ] CHAR-OUT ;

: MEM-WIDTH. ( n -- )
   case
      8 of s" byte ptr " OUT endof
     16 of s" word ptr " OUT endof
     32 of s" dword ptr " OUT endof
     64 of s" qword ptr " OUT endof
      UNKNOWN
   endcase ;

: RM. ( n -- ) {: width:n :}
   DMOD @ 3 = if DRM @ width REG. else width MEM-WIDTH. MEM. then ;

: XRM. ( -- )
   DMOD @ 3 = if DRM @ XMM. else MEM. then ;

: SEP ( -- ) s" , " OUT ;

: PRINT-REL ( n -- ) {: delta:n :}
   DPC @ DI @ + delta + HEX. ;

: INT-PREFIX ( -- )
   DPFX @ 0= DPFX @ $66 = or DLOCK @ 0= and 0= if UNKNOWN then ;

: PLAIN-PREFIX ( -- )
   DPFX @ 0<> DLOCK @ 0<> or if UNKNOWN then ;

: ALU$ ( n -- str )
   case
      0 of s" add" endof 1 of s" or" endof
      2 of s" adc" endof 3 of s" sbb" endof
      4 of s" and" endof 5 of s" sub" endof
      6 of s" xor" endof 7 of s" cmp" endof
      UNKNOWN
   endcase ;

: SHIFT$ ( n -- str )
   case
      0 of s" rol" endof 1 of s" ror" endof
      4 of s" shl" endof 5 of s" shr" endof
      7 of s" sar" endof
      UNKNOWN
   endcase ;

: JCC$ ( n -- str )
   case
      0 of s" jo" endof   1 of s" jno" endof
      2 of s" jb" endof   3 of s" jae" endof
      4 of s" je" endof   5 of s" jne" endof
      6 of s" jbe" endof  7 of s" ja" endof
      8 of s" js" endof   9 of s" jns" endof
     10 of s" jp" endof  11 of s" jnp" endof
     12 of s" jl" endof  13 of s" jge" endof
     14 of s" jle" endof 15 of s" jg" endof
     UNKNOWN
   endcase ;

: CMOV$ ( n -- str )
   case
      0 of s" cmovo" endof  1 of s" cmovno" endof
      2 of s" cmovb" endof  3 of s" cmovae" endof
      4 of s" cmove" endof  5 of s" cmovne" endof
      6 of s" cmovbe" endof 7 of s" cmova" endof
      8 of s" cmovs" endof  9 of s" cmovns" endof
     10 of s" cmovp" endof 11 of s" cmovnp" endof
     12 of s" cmovl" endof 13 of s" cmovge" endof
     14 of s" cmovle" endof 15 of s" cmovg" endof
     UNKNOWN
   endcase ;

: SET$ ( n -- str )
   case
      0 of s" seto" endof  1 of s" setno" endof
      2 of s" setb" endof  3 of s" setae" endof
      4 of s" sete" endof  5 of s" setne" endof
      6 of s" setbe" endof 7 of s" seta" endof
      8 of s" sets" endof  9 of s" setns" endof
     10 of s" setp" endof 11 of s" setnp" endof
     12 of s" setl" endof 13 of s" setge" endof
     14 of s" setle" endof 15 of s" setg" endof
     UNKNOWN
   endcase ;

: IMM. ( n -- ) HEX. ;

: SIMM. ( n -- )
   dup 0 < if [char] - CHAR-OUT negate then IMM. ;

: REG-RM ( str n -- ) {: name:str width:n :}
   name OUT GAP DREG @ width REG. SEP width RM. ;

: RM-REG ( str n -- ) {: name:str width:n :}
   name OUT GAP width RM. SEP DREG @ width REG. ;

: ALU-REG ( -- )
   INT-PREFIX MODRM
   DOP @ 3 rshift ALU$ WIDTH {: name:str width:n :}
   DOP @ 7 and 1 = if name width RM-REG else name width REG-RM then ;

: ALU-IMM ( -- )
   INT-PREFIX MODRM
   DREG @ ALU$ {: name:str :}
   DOP @ $83 = if S8 else WIDTH 16 = if S16 else S32 then then {: value:n :}
   name OUT GAP WIDTH RM. SEP value SIMM. ;

: MOVE ( -- )
   INT-PREFIX MODRM
   DSEG @ 0<> DMOD @ 3 = and if UNKNOWN then
   DOP @ $88 = DOP @ $8A = or if 8 else WIDTH then {: width:n :}
   width 8 = if
      DREG @ BYTE-REG-CHECK
      DMOD @ 3 = if DRM @ BYTE-REG-CHECK then
   then
   DOP @ $8A = DOP @ $8B = or if s" mov" width REG-RM
   else s" mov" width RM-REG then ;

: SREG$ ( n -- str )
   case
      1 of s" cs" endof  2 of s" ss" endof
      UNKNOWN
   endcase ;

: MOVE-SREG ( -- )
   INT-PREFIX MODRM DMOD @ 3 <> if UNKNOWN then
   DREG @ SREG$ {: sreg:str :}
   s" mov" OUT GAP DRM @ WIDTH REG. SEP sreg OUT ;

: MOVE-IMM ( -- )
   INT-PREFIX MODRM
   DREG @ 0<> if UNKNOWN then
   WIDTH 16 = if 2 IMM else 4 IMM then {: value:n :}
   s" mov" OUT GAP WIDTH RM. SEP
   WIDTH 64 = if value 32 SIGNED SIMM. else value IMM. then ;

: MOVE-B8 ( -- )
   INT-PREFIX
   DOP @ $B8 - REX-B + {: reg:n :}
   WIDTH 64 = if 8 else WIDTH 16 = if 2 else 4 then then IMM {: value:n :}
   s" mov" OUT GAP reg WIDTH REG. SEP value IMM. ;

: BRANCH ( -- )
   PLAIN-PREFIX
   DOP @ $E8 = if S32 s" call" else
   DOP @ $E9 = if S32 s" jmp" else S8 s" jmp" then then
   {: delta:n name:str :}
   delta DREL !
   name OUT GAP delta PRINT-REL ;

: COND-BRANCH ( -- )
   PLAIN-PREFIX
   DOP @ $100 and 0<> if S32 else S8 then {: delta:n :}
   DOP @ $F and JCC$ OUT GAP delta PRINT-REL ;

: ALU? ( -- bool )
   DOP @ $40 < DOP @ 7 and dup 1 = swap 3 = or and ;

: DECODE-ONE ( -- bool )
   DOP @ $C3 = if PLAIN-PREFIX s" ret" OUT true exit then
   DOP @ $C9 = if PLAIN-PREFIX s" leave" OUT true exit then
   DOP @ $A4 = if
      DPFX @ $F3 <> DLOCK @ 0<> or D-HASREX @ 0<> or if UNKNOWN then
      s" rep movsb" OUT true exit then
   DOP @ $AA = if
      DPFX @ $F3 <> DLOCK @ 0<> or D-HASREX @ 0<> or if UNKNOWN then
      s" rep stosb" OUT true exit then
   DOP @ $CC = if PLAIN-PREFIX s" int3" OUT true exit then
   DOP @ $9C = if PLAIN-PREFIX s" pushfq" OUT true exit then
   DOP @ $CF = if PLAIN-PREFIX REX-W? 0= if UNKNOWN then s" iretq" OUT true exit then
   DOP @ $90 = if
      DLOCK @ 0<> if UNKNOWN then
      DREX @ 7 and 0<> if UNKNOWN then
      DPFX @ $F3 = if s" pause" OUT else
         DPFX @ 0<> if UNKNOWN then s" nop" OUT then true exit then
   DOP @ $99 = if
      INT-PREFIX REX-W? if s" cqo" else
         DPFX @ $66 = if s" cwd" else s" cdq" then then OUT true exit then
   DOP @ $50 >= DOP @ $5F <= and if
      PLAIN-PREFIX
      DOP @ $58 < if s" push " else s" pop " then OUT
      DOP @ 7 and REX-B + 64 REG. true exit then
   DOP @ $B8 >= DOP @ $BF <= and if MOVE-B8 true exit then
   DOP @ $E8 = DOP @ $E9 = or DOP @ $EB = or if BRANCH true exit then
   DOP @ $70 >= DOP @ $7F <= and if COND-BRANCH true exit then
   false ;

: DECODE-GROUP ( -- bool )
   ALU? if ALU-REG true exit then
   DOP @ $81 = DOP @ $83 = or if ALU-IMM true exit then
   DOP @ $88 >= DOP @ $8B <= and if MOVE true exit then
   DOP @ $C7 = if MOVE-IMM true exit then
   DOP @ $8C = if MOVE-SREG true exit then
   DOP @ $85 = if INT-PREFIX MODRM s" test" WIDTH RM-REG true exit then
   DOP @ $87 = if INT-PREFIX MODRM s" xchg" WIDTH RM-REG true exit then
   DOP @ $8D = if
      INT-PREFIX MODRM DMOD @ 3 = if UNKNOWN then
      s" lea" OUT GAP DREG @ WIDTH REG. SEP MEM. true exit then
   DOP @ $63 = if
      INT-PREFIX MODRM REX-W? 0= if UNKNOWN then
      s" movsxd" OUT GAP DREG @ 64 REG. SEP 32 RM. true exit then
   DOP @ $69 = DOP @ $6B = or if
      INT-PREFIX MODRM
      DOP @ $69 = if WIDTH 16 = if S16 else S32 then else S8 then {: value:n :}
      s" imul" OUT GAP DREG @ WIDTH REG. SEP WIDTH RM. SEP value SIMM.
      true exit then
   false ;

: SHIFT-GROUP ( -- )
   INT-PREFIX MODRM
   DREG @ SHIFT$ OUT GAP WIDTH RM. SEP
   DOP @ $C1 = if NEXT IMM. else s" cl" OUT then ;

: F7-GROUP ( -- )
   INT-PREFIX MODRM
   DREG @ 0 = if
      WIDTH 16 = if 2 else 4 then IMM {: value:n :}
      s" test" OUT GAP WIDTH RM. SEP value IMM. exit then
   DREG @ case
      2 of s" not" endof 3 of s" neg" endof
      4 of s" mul" endof 5 of s" imul" endof
      6 of s" div" endof 7 of s" idiv" endof
      UNKNOWN
   endcase OUT GAP WIDTH RM. ;

: FF-GROUP ( -- )
   INT-PREFIX MODRM
   DREG @ case
      0 of s" inc" endof 1 of s" dec" endof
      2 of s" call" endof 4 of s" jmp" endof
      UNKNOWN
   endcase OUT GAP
   DREG @ 2 = DREG @ 4 = or if 64 else WIDTH then RM. ;

: SIMPLE-GROUP ( -- bool )
   DOP @ $C1 = DOP @ $D3 = or if SHIFT-GROUP true exit then
   DOP @ $F7 = if F7-GROUP true exit then
   DOP @ $FF = if FF-GROUP true exit then
   false ;

: SSE-PREFIX ( n -- ) {: want:n :}
   DPFX @ want <> DLOCK @ 0<> or if UNKNOWN then ;

: SSE-REG-RM ( str -- ) {: name:str :}
   MODRM name OUT GAP DREG @ XMM. SEP XRM. ;

: SSE-RM-REG ( str -- ) {: name:str :}
   MODRM name OUT GAP XRM. SEP DREG @ XMM. ;

: SSE-REG-RM-IMM ( str -- )
   SSE-REG-RM SEP NEXT IMM. ;

: SSE-SCALAR ( -- bool )
   DOP @ $110 = if $F2 SSE-PREFIX s" movsd" SSE-REG-RM true exit then
   DOP @ $111 = if $F2 SSE-PREFIX s" movsd" SSE-RM-REG true exit then
   DOP @ $158 = if $F2 SSE-PREFIX s" addsd" SSE-REG-RM true exit then
   DOP @ $15C = if $F2 SSE-PREFIX s" subsd" SSE-REG-RM true exit then
   DOP @ $159 = if $F2 SSE-PREFIX s" mulsd" SSE-REG-RM true exit then
   DOP @ $15E = if $F2 SSE-PREFIX s" divsd" SSE-REG-RM true exit then
   DOP @ $151 = if $F2 SSE-PREFIX s" sqrtsd" SSE-REG-RM true exit then
   DOP @ $154 = if $66 SSE-PREFIX s" andpd" SSE-REG-RM true exit then
   DOP @ $157 = if $66 SSE-PREFIX s" xorpd" SSE-REG-RM true exit then
   DOP @ $12E = if $66 SSE-PREFIX s" ucomisd" SSE-REG-RM true exit then
   DOP @ $1C2 = if
      $F2 SSE-PREFIX MODRM NEXT {: pred:n :}
      s" cmpsd" OUT GAP DREG @ XMM. SEP XRM. SEP pred IMM.
      true exit then
   false ;

: SSE-CONVERT ( -- bool )
   DOP @ $15A = DPFX @ $F3 = and if
      $F3 SSE-PREFIX s" cvtss2sd" SSE-REG-RM true exit then
   DOP @ $15A = if $F2 SSE-PREFIX s" cvtsd2ss" SSE-REG-RM true exit then
   DOP @ $12A = if
      $F2 SSE-PREFIX REX-W? 0= if UNKNOWN then MODRM
      s" cvtsi2sd" OUT GAP DREG @ XMM. SEP 64 RM. true exit then
   DOP @ $12C = if
      $F2 SSE-PREFIX REX-W? 0= if UNKNOWN then MODRM
      s" cvttsd2si" OUT GAP DREG @ 64 REG. SEP XRM. true exit then
   DOP @ $16E = if
      $66 SSE-PREFIX REX-W? 0= if UNKNOWN then MODRM
      s" movq" OUT GAP DREG @ XMM. SEP 64 RM. true exit then
   DOP @ $17E = if
      $66 SSE-PREFIX REX-W? 0= if UNKNOWN then MODRM
      s" movq" OUT GAP 64 RM. SEP DREG @ XMM. true exit then
   false ;

\ vfmadd213sd, the one VEX instruction decoded: C4; R X B inverted, map 0F38;
\ W1, vvvv inverted, L0, pp 66; A9 /r. VEX after a legacy prefix or REX is #UD.
: VEX-FMA ( -- bool )
   DOP @ $C4 <> if false exit then
   PLAIN-PREFIX D-HASREX @ 0<> if UNKNOWN then
   NEXT {: b1:n :}  NEXT {: b2:n :}
   b1 $1F and 2 <> b2 $87 and $81 <> or if UNKNOWN then
   NEXT $A9 <> if UNKNOWN then
   b1 5 rshift 7 xor 8 or DREX !
   MODRM
   s" vfmadd213sd" OUT GAP DREG @ XMM. SEP
   b2 3 rshift 15 and 15 xor XMM. SEP XRM.
   true ;

: SSE-PACKED ( -- bool )
   DOP @ $17F = if $F3 SSE-PREFIX s" movdqu" SSE-RM-REG true exit then
   DOP @ $16F = DPFX @ $F3 = and if $F3 SSE-PREFIX s" movdqu" SSE-REG-RM true exit then
   DOP @ $16F = if $66 SSE-PREFIX s" movdqa" SSE-REG-RM true exit then
   DOP @ $1FE = if $66 SSE-PREFIX s" paddd" SSE-REG-RM true exit then
   DOP @ $16C = if $66 SSE-PREFIX s" punpcklqdq" SSE-REG-RM true exit then
   DOP @ $170 = if $66 SSE-PREFIX s" pshufd" SSE-REG-RM-IMM true exit then
   DOP @ $200 = if $66 SSE-PREFIX s" pshufb" SSE-REG-RM true exit then
   DOP @ $235 = if $66 SSE-PREFIX s" pmovzxdq" SSE-REG-RM true exit then
   DOP @ $30F = if $66 SSE-PREFIX s" palignr" SSE-REG-RM-IMM true exit then
   false ;

: SHA-ROUNDS ( -- bool )
   DOP @ $2CB = if
      0 SSE-PREFIX s" sha256rnds2" SSE-REG-RM SEP 0 XMM. true exit then
   DOP @ $2CC = if 0 SSE-PREFIX s" sha256msg1" SSE-REG-RM true exit then
   DOP @ $2CD = if 0 SSE-PREFIX s" sha256msg2" SSE-REG-RM true exit then
   false ;

: SSE-OTHER ( -- bool )
   DOP @ $110 = DOP @ $111 = or DPFX @ $F3 = and if
      DLOCK @ 0<> if UNKNOWN then
      DOP @ $110 = if s" movss" SSE-REG-RM else s" movss" SSE-RM-REG then
      true exit then
   DOP @ $11E = DPFX @ $F3 = and if
      DLOCK @ 0<> if UNKNOWN then
      MODRM DREG @ 7 <> DRM @ 2 <> or DMOD @ 3 <> or if UNKNOWN then
      s" endbr64" OUT true exit then
   false ;

: TWO-CONTROL ( -- bool )
   DOP @ $105 = if PLAIN-PREFIX s" syscall" OUT true exit then
   DOP @ $10B = if PLAIN-PREFIX s" ud2" OUT true exit then
   DOP @ $1A2 = if PLAIN-PREFIX s" cpuid" OUT true exit then
   DOP @ $1AE = if
      PLAIN-PREFIX MODRM DREG @ 6 <> DRM @ 0 <> or DMOD @ 3 <> or if UNKNOWN then
      s" mfence" OUT true exit then
   DOP @ $11F = if
      INT-PREFIX MODRM DREG @ 0<> if UNKNOWN then
      s" nop" OUT GAP WIDTH RM. true exit then
   DOP @ $180 >= DOP @ $18F <= and if COND-BRANCH true exit then
   DOP @ $190 >= DOP @ $19F <= and if
      INT-PREFIX MODRM DREG @ 0<> if UNKNOWN then
      DMOD @ 3 = if DRM @ BYTE-REG-CHECK then
      DOP @ $F and SET$ OUT GAP 8 RM. true exit then
   DOP @ $140 >= DOP @ $14F <= and if
      INT-PREFIX MODRM DOP @ $F and CMOV$ WIDTH REG-RM true exit then
   false ;

: TWO-INT ( -- bool )
   DOP @ $1B6 = DOP @ $1B7 = or DOP @ $1BE = or DOP @ $1BF = or if
      INT-PREFIX MODRM
      DOP @ $1B6 = DOP @ $1B7 = or if s" movzx" else s" movsx" then
      OUT GAP DREG @ WIDTH REG. SEP
      DOP @ 1 and 0<> if 16 else 8 then RM.
      true exit then
   DOP @ $1AF = if INT-PREFIX MODRM s" imul" WIDTH REG-RM true exit then
   DOP @ $1BC = DOP @ $1BD = or if
      INT-PREFIX MODRM
      DOP @ $1BC = if s" bsf" else s" bsr" then WIDTH REG-RM true exit then
   DOP @ $1C1 = DOP @ $1B1 = or if
      DLOCK @ 0= if UNKNOWN then
      DPFX @ 0<> if UNKNOWN then
      MODRM
      DMOD @ 3 = if UNKNOWN then
      s" lock " OUT
      DOP @ $1C1 = if s" xadd" else s" cmpxchg" then
      WIDTH RM-REG true exit then
   false ;

: DECODE-TWO ( -- bool )
   TWO-CONTROL if true exit then
   SSE-OTHER if true exit then
   SSE-SCALAR if true exit then
   SSE-PACKED if true exit then
   SHA-ROUNDS if true exit then
   SSE-CONVERT if true exit then
   TWO-INT if true exit then
   false ;

private

: DECODE ( str n -- ) {: s:str pc:n :}
   s STR:DATA DA ! s STR:LEN DU ! pc DPC ! 0 DI ! 0 DREX ! 0 D-HASREX ! 0 DPFX ! 0 DLOCK ! 0 DRIP ! 0 DSEG !
   s STR:LEN 0= if TRUNC then
   PREFIXES OPCODE
   \ The one segment Habu names is fs:, and only in a mov's memory operand.
   DSEG @ 0<> DOP @ $88 < DOP @ $8B > or and if UNKNOWN then
   DECODE-ONE if exit then
   DECODE-GROUP if exit then
   SIMPLE-GROUP if exit then
   VEX-FMA if exit then
   DECODE-TWO if exit then
   UNKNOWN ;

\ The decoder rejects loop and jrcxz. `syscall`, whose rcx is its own rip, is
\ none: tier 0 emits no syscall.
: PC-USE ( -- pc-use )
   DOP @ {: op:n :}
   op $FF = DREG @ 2 = and
   op $70 >= op $7F <= and or  op $180 >= op $18F <= and or if
      construct pc-use other exit
   then
   DRIP @ 0<> if DRIP @ construct pc-use operand exit then
   op $E8 = if DREL @ construct pc-use call exit then
   op $E9 = op $EB = or if DREL @ construct pc-use jump exit then
   construct pc-use none ;

public

\ Returns the consumed byte count (1..15).
: DIS1 ( str n -- n )
   false DQUIET !  DECODE DI @ ;

\ The instruction's byte count (1..15) and its pc-use. It throws as DIS1 does.
: SPAN ( str -- n pc-use )
   true DQUIET !  0 DECODE  DI @ PC-USE ;

;package
