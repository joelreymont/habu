\ siphash.f - keyed SipHash-2-4 with a 64-bit result. Keyed with a secret drawn
\ per owner (src/lib/entropy.f), a table spreads names an adversary cannot aim
\ at one bucket, which an unkeyed hash such as FNV cannot promise. k0 is the
\ key's bytes 0..7 little-endian, k1 bytes 8..15. At any alignment ABSORB-WORD
\ answers the same hash as eight ABSORB-BYTEs of its bytes, low byte first;
\ FINISH answers BYTES's hash and spends the state.
\ STORAGE CLASS. CALLER-OWNED: distinct `state` records serve concurrent Tasks.

require src/lib/error.f
require src/lib/le.f

package SIPHASH

\ The initialization constants, the ASCII of "somepseudorandomlygeneratedbytes".
$736F6D6570736575 constant INIT0
$646F72616E646F6D constant INIT1
$6C7967656E657261 constant INIT2
$7465646279746573 constant INIT3
$FF constant FINAL-MARK            \ xored into v2 before the finalization rounds
8 constant BLOCK-BYTES
7 constant BLOCK-MASK
56 constant LEN-SHIFT              \ the message length's low byte tops the last block

public
STRUCTURE state OPAQUE DERIVE addr
   FIELD v0 n
   FIELD v1 n
   FIELD v2 n
   FIELD v3 n
   FIELD tail n
   FIELD len n
;STRUCTURE
private

\ One SipRound, wholly on the stack: a call per step or rotation would cost
\ more than the step. A half-step takes a b to a+b and (b rotl k) xor a+b.
: ROUND ( n n n n -- n n n n )
   tuck +  swap dup 16 lshift swap 48 rshift or  over xor
   2swap                                  \ v2 v3 v0 v1
   tuck +  swap dup 13 lshift swap 51 rshift or  over xor
   swap dup 32 lshift swap 32 rshift or  swap
   -rot swap                              \ v2 v1 v0 v3
   tuck +  swap dup 21 lshift swap 43 rshift or  over xor
   2swap                                  \ v0 v3 v2 v1
   tuck +  swap dup 17 lshift swap 47 rshift or  over xor
   swap dup 32 lshift swap 32 rshift or  swap
   swap rot ;


\ One block m: the 2 of SipHash-2-4 is its two rounds.
: MIX ( n n n n n -- n n n n )
   {: m:n :}
   m xor  ROUND ROUND  2swap swap m xor swap 2swap ;


\ The last block m, then the 4 of SipHash-2-4: four finalization rounds.
: FINAL ( n n n n n -- n )
   MIX  swap FINAL-MARK xor swap  ROUND ROUND ROUND ROUND  xor xor xor ;


: KEYED ( n n -- n n n n )
   {: k0:n k1:n :}
   k0 INIT0 xor  k1 INIT1 xor  k0 INIT2 xor  k1 INIT3 xor ;


: V@ ( ^state -- n n n n )
   {: s:^ :}
   s STATE-V0 @  s STATE-V1 @  s STATE-V2 @  s STATE-V3 @ ;


: V! ( n n n n ^state -- )
   {: v0:n v1:n v2:n v3:n s:^ :}
   v0 s STATE-V0 !  v1 s STATE-V1 !  v2 s STATE-V2 !  v3 s STATE-V3 ! ;


\ The bytes of a block's tail, fewer than eight, little-endian: one load of
\ each width the length's bits name, widest first.
: PARTIAL@ ( str -- n )
   {: s:str :}
   s STR:DATA {: at:^u8 :}  s STR:LEN {: len:n :}
   len 4 and 0<> if at LE:U32@ else 0 then
   len 2 and 0<> if at len 4 and + LE:U16@  len 4 and 8 * lshift or then
   len 1 and 0<> if at len 6 and + c@  len 6 and 8 * lshift or then ;


\ Mixes the n bytes' whole blocks, leaving the n mod 8 after them unread.
: MIX-BLOCKS ( n n n n ^u8 n -- n n n n )
   {: at:^u8 n:n :}
   n BLOCK-BYTES / 0 ?do  at i BLOCK-BYTES * + LE:U64@ MIX  loop ;


\ Ors bytes that fit the open block into the tail, low byte first, and mixes
\ the block they fill.
: ABSORB-PART ( ^state str -- )
   {: s:^ part:str :}
   part STR:LEN 0= if exit then
   s STATE-LEN @ {: len:n :}
   part PARTIAL@  len BLOCK-MASK and 8 * lshift
   s STATE-TAIL @ or {: tail:n :}
   len part STR:LEN + {: end:n :}
   end s STATE-LEN !
   end BLOCK-MASK and 0= if s V@ tail MIX s V! 0 else tail then
   s STATE-TAIL ! ;


\ Mixes n bytes, whole blocks, into a state at a block boundary.
: BLOCKS ( ^state ^u8 n -- )
   {: s:^ from:^ n:n :}
   s V@  from n MIX-BLOCKS  s V!
   s STATE-LEN @ n + s STATE-LEN ! ;

public

: INIT ( ^state n n -- )
   {: s:^ k0:n k1:n :}
   k0 k1 KEYED s V!
   0 s STATE-TAIL !
   0 s STATE-LEN ! ;


: ABSORB-BYTE ( ^state u8 -- )
   {: s:^ b:u8 :}
   s STATE-LEN @ {: len:n :}
   b $FF and  len BLOCK-MASK and 8 * lshift  s STATE-TAIL @ or {: tail:n :}
   len 1+ s STATE-LEN !
   len BLOCK-MASK and BLOCK-MASK = if
      s V@ tail MIX s V!
      0 s STATE-TAIL !
   else
      tail s STATE-TAIL !
   then ;


: ABSORB-WORD ( ^state n -- )
   {: s:^ w:n :}
   s STATE-LEN @ {: len:n :}
   len BLOCK-MASK and 8 * {: shift:n :}
   len BLOCK-BYTES + s STATE-LEN !
   shift 0= if s V@ w MIX s V! exit then
   s V@  w shift lshift  s STATE-TAIL @ or  MIX s V!
   w 64 shift - rshift s STATE-TAIL ! ;


: ABSORB$ ( ^state str -- )
   {: s:^ text:str :}
   text str> {: bytes size:n :}
   s STATE-LEN @ negate BLOCK-MASK and  size min {: lead:n :}
   size lead - BLOCK-MASK invert and {: whole:n :}
   s bytes lead >str ABSORB-PART
   s bytes lead + whole BLOCKS
   s  bytes lead + whole +  size lead - whole -  >str ABSORB-PART ;


: FINISH ( ^state -- n )
   {: s:^ :}
   s V@  s STATE-LEN @ LEN-SHIFT lshift  s STATE-TAIL @ or  FINAL ;


: BYTES ( n n str -- n )
   {: k0:n k1:n s:str :}
   s STR:LEN 0 < if E-SPAN-LENGTH throw then
   s STR:LEN BLOCK-MASK invert and {: whole:n :}
   s STR:DATA whole +  s STR:LEN whole -  >str PARTIAL@
   s STR:LEN LEN-SHIFT lshift or {: last:n :}
   k0 k1 KEYED  s STR:DATA whole MIX-BLOCKS  last FINAL ;

;package
