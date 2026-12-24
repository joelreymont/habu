\ address-carrier.f - the arm64 data address chain shape and its writer. A matching
\ shape grants no provenance: callers still need an address-cell entry or a
\ created-owner record. Its own package, not RELOC: the engine bakes
\ layout.f, which owns RELOC, and the image tools that load this file on a
\ target engine may not reopen it (docs/forth-card.md § 6).

require src/arch/arm64/asm.f

package ADDRESS-CARRIER
public

\ ADDR-OPC-MASK keeps a MOVZ or MOVK word without its 16-bit immediate;
\ ADDR-RD-MASK is its destination field, ADDR-RD-BITS wide.
$FFE0001F constant ADDR-OPC-MASK
$FFFF constant ADDR-IMM-MASK
$1F constant ADDR-RD-MASK
5 constant ADDR-RD-BITS

private

\ The chain's own instruction word, a private copy as every reader of this
\ shape keeps one.
: W32@ ( ^u8 -- n ) {: p:^ :}
   p c@  p 1+ c@ 8 lshift or  p 2 + c@ 16 lshift or  p 3 + c@ 24 lshift or ;

: W32! ( n ^u8 -- ) {: w:n p:^ :}
   w >U8 p c!  w 8 rshift >U8 p 1+ c!  w 16 rshift >U8 p 2 + c!  w 24 rshift >U8 p 3 + c! ;

\ The hw field of the chain's first word, its MOVZ: the shift of that word's
\ half in units of 16 bits.
: FIRST-HW ( ^u8 -- n ) W32@ 21 rshift 3 and ;

public

\ Write val into the chain at p, one register, never x20, the task base: first-word
\ hw 1 is MOVZ lsl16; MOVK, val below 2^32; hw 2 is MOVZ lsl32; MOVK lsl16; MOVK.
: SET-CHAIN-VALUE ( n ^u8 -- ) {: val:n p:^ :}
   p FIRST-HW {: top:n :}
   top 1+ 0 ?do
      p i 4 * + W32@ ADDR-OPC-MASK and
      val top i - 16 * rshift ADDR-IMM-MASK and ADDR-RD-BITS lshift or
      p i 4 * + W32!
   loop ;
\ Relocate a live data address in an AOT image whose DATA shares the
\ text's slide. The shadow reserves two or three instruction words, so
\ the final link changes neither the following call sites nor their offsets.
\ A null/dead address is still a zero MOV chain, not the current PC.
\ The caller only provides an original, unpatched carrier.
: SET-LINKED-VALUE ( n n ^u8 bool -- )
   {: val:n at:n p:^ relative?:bool :}
   relative? 0= val 0= or if val p SET-CHAIN-VALUE exit then
   p FIRST-HW {: top:n :}
   p W32@ ADDR-RD-MASK and val at A64ASM:ENC-ADRP-ADD
   p 4 + W32! p W32!
   top 2 = if A64ASM:ENC-NOP p 8 + W32! then ;
;package
