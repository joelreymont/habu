\ x86-64-frame-census.f - walks every code unit of this x86-64 engine and
\ prints each unit and offset that breaks its frame records: push rbp; mov
\ rbp, rsp past a unit's first instruction, or past the one after
\ DATA-CLEARS for a unit that opens with it, in a linear sweep; a ret, or a
\ jump to a unit's start or a ret byte, with a record open; a close (leave or
\ pop rbp) not directly followed by one of them or a jump through a register;
\ a jump through a register after a 5D or C9 byte that is no close; a unit
\ with no record that moves rsp, but for the entries C or a signal enter. A
\ call, here to a helper that never returns, or a throw's switch to its
\ catcher's rbp, leaves a record open. Needs a native x86-64 engine.
require src/lib/test/assert.f
require src/lib/sort.f
require src/arch/x86-64/disasm.f
require src/compiler/native/dict.f
require src/habu/xref.f

package X64-FRAME-CENSUS
using NDICT
private

CAST: N>U8 ( n -- ^u8 )
: B@ ( n -- n ) N>U8 c@ ;

\ ---- every unit's start, sorted ----------------------------------------------
DYNAMIC-BUFFER STARTS n
variable NSTARTS

\ Each unit of record r, a retired one's too, whose code stays: q takes its
\ start, its end and r.
: UNITS-OF ( n [ n n n -- ] -- ) {: r:n q :}
   r XREF-REC {: rec:^ :}
   rec XREF-CODE-BYTES {: len:n :}
   len 0= if exit then
   rec XREF-START {: start:n :}
   start 0= if exit then
   start len + {: end:n :}
   rec UNITS-AT {: u:n :}
   start
   u 0<> if
      u UNITS-MORE 0 ?do
         u i UNIT-START {: s:n :}
         dup s <  s end <  and if  s r q execute  s  then
      loop
   then
   end r q execute ;

: START+ ( n n n -- )
   2drop  NSTARTS @ 1+ STARTS-RESERVE  NSTARTS @ STARTS !  1 NSTARTS +! ;

: COLLECT ( -- )
   0 NSTARTS !
   ndict@ 0 ?do i [: START+ ;] UNITS-OF loop
   0 STARTS NSTARTS @ [: < ;] SORT:SORT! ;

variable TARGET
: UNIT-START? ( n -- bool )
   dup TARGET !
   0 NSTARTS @ [: STARTS @ TARGET @ < ;] SORT:PARTITION-POINT {: k:n :}
   k NSTARTS @ < if k STARTS @ = else drop false then ;

\ A jump may leave a unit for a unit's start or a ret byte.
: EXIT-TARGET? ( n -- bool ) dup UNIT-START? if drop true exit then  B@ $C3 = ;

\ ---- instructions -------------------------------------------------------------
: REX? ( n -- bool ) $F0 and $40 = ;
\ The REX prefix (0 for none) and the opcode's address.
: OPC ( n -- n n ) {: a:n :} a B@ REX? if a B@ a 1+ else 0 a then ;
: MOD ( n -- n ) 1+ B@ 6 rshift ;
: REG ( n -- n ) 1+ B@ 3 rshift 7 and ;
: RM ( n -- n ) 1+ B@ 7 and ;

: FF-REG? ( n n -- bool ) {: a:n r:n :}
   a OPC {: rex:n o:n :}
   o B@ $FF = if o REG r = else false then ;
: JMP-REG? ( n -- bool ) 4 FF-REG? ;
: UD2? ( n -- bool ) {: a:n :} a B@ $0F =  a 1+ B@ $0B =  and ;

\ A write of rbp other than push and pop: a throw's switch to its catcher's frame.
: RBP-WRITE? ( n -- bool ) {: a:n :}
   a OPC {: rex:n o:n :}
   o B@ {: op:n :}
   op $8B =  op $8D = or if o REG 5 =  rex 4 and 0=  and exit then
   op $89 = if o MOD 3 =  o RM 5 = and  rex 1 and 0=  and exit then
   false ;

: RSP-WRITE? ( n -- bool ) {: a:n :}
   a OPC {: rex:n o:n :}
   o B@ {: op:n :}
   op $83 =  op $81 = or if
      o MOD 3 =  o RM 4 = and  o REG 7 <> and  rex 1 and 0=  and exit
   then
   op $89 = if o MOD 3 =  o RM 4 = and  rex 1 and 0=  and exit then
   op $8B =  op $8D = or if o REG 4 =  rex 4 and 0=  and exit then
   false ;

\ push, pop, call, enter, leave, pushf, popf, or a write of rsp.
: STACK-OP? ( n -- bool ) {: a:n :}
   a OPC {: rex:n o:n :}
   o B@ {: op:n :}
   op $50 >=  op $5F <= and if true exit then
   op $6A =  op $68 = or  op $9C = or  op $9D = or  op $C8 = or  op $C9 = or
   op $E8 = or if true exit then
   op $FF = if o REG 2 =  o REG 6 = or exit then
   a RSP-WRITE? ;

: S8 ( n -- n ) B@ dup $80 and 0<> if 256 - then ;
: S32 ( n -- n ) N>U8 LE:U32@ dup $80000000 and 0<> if $100000000 - then ;

\ An unconditional relative jump's target, else 0.
: JMP-TARGET ( n n -- n ) {: a:n len:n :}
   a B@ $E9 = if a len +  a 1+ S32 + exit then
   a B@ $EB = if a len +  a 1+ S8 + exit then
   0 ;

\ A conditional jump's target, else 0.
: JCC-TARGET ( n n -- n ) {: a:n len:n :}
   a B@ {: b:n :}
   b $70 >=  b $7F <= and if a len +  a 1+ S8 + exit then
   b $0F =  a 1+ B@ $80 >= and  a 1+ B@ $8F <= and if a len +  a 2 + S32 + exit then
   0 ;

\ ---- the walk -----------------------------------------------------------------
0 constant NONE
1 constant OPEN
2 constant CLOSED
3 constant SWITCHED

variable U-START  variable U-END  variable U-REC
variable PA  variable PS  variable DONE
variable FAILS  variable UNITS
DYNAMIC-BUFFER SEEN u8
DYNAMIC-BUFFER WORK n
variable NWORK

: FAIL ( str -- ) {: msg:str :}
   U-REC @ XREF-REC XREF-NAME$ type
   s"  +" type  PA @ U-START @ - .  msg type cr
   1 FAILS +! ;

: END-PATH ( -- ) true DONE ! ;
: IN-UNIT? ( n -- bool ) dup U-START @ >=  swap U-END @ < and ;

\ Whether (address, state) is new to this unit's walk; marks it seen.
: FRESH? ( n n -- bool ) {: a:n st:n :}
   a U-START @ - SEEN {: at:^u8 :}
   1 st lshift {: bit:n :}
   at c@ bit and 0<> if false exit then
   at c@ bit or >U8 at c!  true ;

: PUSH-WORK ( n n -- ) {: a:n st:n :}
   NWORK @ 1+ WORK-RESERVE
   a 4 * st +  NWORK @ WORK !  1 NWORK +! ;

: FOLLOW ( n -- ) dup IN-UNIT? if PS @ PUSH-WORK else drop then ;

variable LEN
: SPAN-AT ( -- n )
   [: PA @ N>U8  U-END @ PA @ -  >str X64DIS:SPAN drop LEN ! ;] catch {: rc:n :}
   rc 0= if LEN @ exit then
   s" : the decoder knows no such instruction" FAIL  END-PATH 0 ;

: STEP-CLOSED ( n -- ) {: len:n :}
   PA @ B@ $C3 = if END-PATH exit then
   PA @ JMP-REG? if END-PATH exit then
   PA @ len JMP-TARGET {: t:n :}
   t 0<> if
      t EXIT-TARGET? 0= if s" : a closed record jumps elsewhere than a unit's start or a ret" FAIL then
      END-PATH exit
   then
   s" : the record closes and the unit goes on" FAIL  END-PATH ;

\ A jump through a register after a 5D or C9 byte that is no close.
: REG-JUMP-AFTER-CLOSE-BYTE ( -- )
   PA @ 1- B@ {: b:n :}
   b $5D =  b $C9 = or if s" : a jump through a register follows a close byte that is no close" FAIL then ;

: STEP-OPEN ( n -- ) {: len:n :}
   PA @ B@ {: b:n :}
   b $C9 =  b $5D = or if CLOSED PS !  len PA +! exit then
   PA @ RBP-WRITE? if SWITCHED PS !  len PA +! exit then
   b $C3 = if s" : ret with the record open" FAIL  END-PATH exit then
   PA @ JMP-REG? if s" : a jump through a register with the record open" FAIL  END-PATH exit then
   PA @ len JMP-TARGET {: t:n :}
   t 0<> if
      t IN-UNIT? if t FOLLOW else
         t EXIT-TARGET? if s" : a jump to a unit's start or a ret with the record open" FAIL then
      then
      END-PATH exit
   then
   PA @ len JCC-TARGET {: c:n :}
   c 0<> if
      c IN-UNIT? if c FOLLOW else
         c EXIT-TARGET? if s" : a branch to a unit's start or a ret with the record open" FAIL then
      then
   then
   PA @ UD2? if END-PATH exit then
   len PA +! ;

: STEP-SWITCHED ( n -- ) {: len:n :}
   PA @ B@ $C3 = if s" : ret in a catcher's frame" FAIL  END-PATH exit then
   PA @ JMP-REG? if REG-JUMP-AFTER-CLOSE-BYTE  END-PATH exit then
   PA @ len JMP-TARGET {: t:n :}
   t 0<> if t FOLLOW  END-PATH exit then
   PA @ len JCC-TARGET {: c:n :}
   c 0<> if c FOLLOW then
   PA @ UD2? if END-PATH exit then
   len PA +! ;

\ The entries C or a signal enter, which may move rsp without a record: the
\ boot's start and the signal entries.
: C-ENTRY? ( -- bool )
   U-REC @ XREF-REC XREF-NAME$ {: n:str :}
   n s" (GO)" STR:=  n s" (ENTRY)" STR:= or
   n s" (SAMPLE-ENTRY)" STR:= or  n s" (CRASH-HANDLER)" STR:= or
   n s" (SIGNAL-STUB)" STR:= or  n s" (BP-HANDLER)" STR:= or ;

: STEP-NONE ( n -- ) {: len:n :}
   PA @ STACK-OP? if
      C-ENTRY? 0= if s" : a unit without a record moves rsp" FAIL then
      END-PATH exit
   then
   PA @ B@ $C3 = if END-PATH exit then
   PA @ JMP-REG? if END-PATH exit then
   PA @ len JMP-TARGET {: t:n :}
   t 0<> if t FOLLOW  END-PATH exit then
   PA @ len JCC-TARGET {: c:n :}
   c 0<> if c FOLLOW then
   PA @ UD2? if END-PATH exit then
   len PA +! ;

: STEP ( -- )
   PA @ IN-UNIT? 0= if
      PS @ NONE <> if s" : falls past the unit's end" FAIL then
      END-PATH exit
   then
   PA @ PS @ FRESH? 0= if END-PATH exit then
   SPAN-AT {: len:n :}
   DONE @ if exit then
   PS @ OPEN = if len STEP-OPEN exit then
   PS @ CLOSED = if len STEP-CLOSED exit then
   PS @ SWITCHED = if len STEP-SWITCHED exit then
   len STEP-NONE ;

: PATH ( n -- ) {: w:n :}
   w 4 / PA !  w 3 and PS !  false DONE !
   begin DONE @ 0= while STEP repeat ;

: RECORDED? ( n -- bool ) {: a:n :}
   a B@ $55 =  a 1+ B@ $48 = and  a 2 + B@ $89 = and  a 3 + B@ $E5 = and ;

\ mov r11, r13; xor r13d, r13d, the six bytes linux-x86-64/rows.f CB-SAVE-VM,
\ puts before its push rbp; mov rbp, rsp, as a little-endian 48-bit value.
$ED3145EB894D constant DATA-CLEARS

\ The push rbp of the record the unit at start opens: start, or the one after
\ DATA-CLEARS; 0 when it opens none.
: PUSH-AT ( n -- n ) {: start:n :}
   start RECORDED? if start exit then
   start 6 + {: push:n :}
   start N>U8 LE:U64@ $FFFFFFFFFFFF and DATA-CLEARS =
   push RECORDED? and if push exit then
   0 ;

\ Every instruction of the unit in order, from its start: no record opens
\ past the start, or past the instruction after DATA-CLEARS there.
: SWEEP ( -- )
   U-START @ PUSH-AT {: push:n :}
   U-START @ PA !  false DONE !
   begin PA @ U-END @ <  DONE @ 0= and while
      PA @ push <>  PA @ RECORDED? and if s" : a frame record opens inside the unit" FAIL then
      SPAN-AT {: len:n :}
      len PA +!
   repeat ;

: WALK ( n n n -- ) {: start:n end:n r:n :}
   start U-START !  end U-END !  r U-REC !
   SWEEP
   end start - {: len:n :}
   len SEEN-RESERVE
   len 0 ?do 0 >U8 i SEEN c! loop
   0 NWORK !
   start PUSH-AT {: push:n :}
   push 0<> if push 4 + OPEN else start NONE then PUSH-WORK
   begin NWORK @ 0 > while
      -1 NWORK +!  NWORK @ WORK @ PATH
   repeat
   1 UNITS +! ;

: CENSUS ( -- )
   0 FAILS !  0 UNITS !
   COLLECT
   ndict@ 0 ?do i [: WALK ;] UNITS-OF loop ;

public
: RUN ( -- )
   T-RESET
   s" every unit keeps the frame record rule" T-LABEL
   CENSUS  FAILS @ 0 T=  UNITS @ 0 > TTRUE  T-NEXT
   T-REPORT ;

;using
;package
X64-FRAME-CENSUS:RUN
