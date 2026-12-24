\ icode.f — A64ICODE, the ARM64 single-pass assembler: EMITW appends asm.f
\ encodings to the CODE window; labels resolve B/BL, B.cond, CBZ/CBNZ, ADR and
\ LOFF, sites, backward at once and forward by backpatch. ASM-CP counts words;
\ a branch or ADR distance reaches its asm.f encoder in bytes. Every label
\ reference, DLBL, cells included, and every BYTES, run is recorded until
\ ARESET; CUT removes code and re-encodes the references that stay.
require src/core/exit-status.f
require src/core/rejection.f
require src/arch/arm64/asm.f
require src/core/layout-buffer.f
require src/core/dynamic-storage.f
require src/lib/adt/nullable.f
require src/habu/layout.f
require src/habu/literal-pool.f
package A64ICODE
using A64ASM
public

\ ---- the window this assembler emits into ------------------------------------
\ ADR, reaches ADR-HI (1 MiB) from its site; past it FX-REACH dies `icode: adr out of reach`.
\ CODE is a demand-paged anonymous mapping taken on first use and returned by
\ ASM-RELEASE; nothing walks the span, so the window costs reserved address
\ space only. A B/BL across the window must fit REL26-HI words (128 MiB).
$1E00000 constant AOT-SECTION-CAP  \ aggregate payload budget, including framing/alignment
ADR-HI AOT-SECTION-CAP + constant CODE-CAP-BYTES
CODE-CAP-BYTES 4 / constant CODE-CAP-WORDS
\ The fixup tables FXS, FXN and FXK hold $2000 entries each: the native recovery
\ build's identity shadow branches pass 4096 labels, and their pending fixups
\ share these tables. LBLP and FXH grow on demand.
$2000 constant ICODE-TAB-CELLS
$3 constant ICODE-TAB-COUNT
ICODE-TAB-CELLS ICODE-TAB-COUNT * cells constant ICODE-TAB-BYTES
TYPED-VARIABLE CODE-A nullable<u8> SCRATCH-ONLY
TYPED-VARIABLE ICODE-TAB-A nullable<n> SCRATCH-ONLY
variable ASM-CP
variable I-SITE
variable I-LBL
variable I-KIND
variable I-COND
variable I-RD
variable I-X
variable I-N
variable I-W

: CODE-ALLOC ( -- ^u8 )
   CODE-CAP-BYTES map-anon 0 <> if
      drop CODE-CAP-BYTES s" the image writer's code buffer" REJECTION:MAP-PASS then ;

: CODE ( -- ^u8 )
   CODE-A @ MATCH nullable
      none OF CODE-ALLOC dup NULLABLE:SOME CODE-A ! ENDOF
      some OF ENDOF
   ;MATCH ;

: ICODE-TAB-ALLOC ( -- ^n )
   ICODE-TAB-BYTES map-anon 0 <> if
      drop ICODE-TAB-BYTES s" the image writer's instruction table" REJECTION:MAP-PASS then
   CELL-VIEW ;

: ICODE-TABS ( -- ^n )
   ICODE-TAB-A @ MATCH nullable
      none OF ICODE-TAB-ALLOC dup NULLABLE:SOME ICODE-TAB-A ! ENDOF
      some OF ENDOF
   ;MATCH ;

: ICODE-TAB ( n -- ^n )
   ICODE-TABS swap ICODE-TAB-CELLS * cells + ;

private

\ The code region lies past the largest text and its tail, and its far end
\ within BL reach of __text.
: REGION-CHECK ( -- )
   CODE-OFF CODE-CAP-BYTES + PROT-PAGE-MAX + REGION-OFF > if
      s" layout: the largest text and its tail pass REGION-OFF"
      EXIT-STATUS:IMAGE die
   then
   REGION-OFF REGION + BL-REACH > if
      s" layout: the code region's end passes BL reach of the image"
      EXIT-STATUS:BL-RANGE die
   then ;
REGION-CHECK

\ One record per reference: REF-SITES its first word, REF-TARGETS the
\ label number or DATA byte offset, REF-KINDS its kind. ARESET empties them
\ with the code buffer.
DYNAMIC-BUFFER REF-SITES n
DYNAMIC-BUFFER REF-TARGETS n
DYNAMIC-BUFFER REF-KINDS n
variable NREF
\ One data span per BYTES, run: SPAN-FIRSTS its first word, SPAN-ENDS the word
\ after its padding. Control never passes from a span's words into code.
DYNAMIC-BUFFER SPAN-FIRSTS n
DYNAMIC-BUFFER SPAN-ENDS n
variable NSPAN
4 constant FX-CELL                  \ DLBL,: the label's byte offset as one cell; never pending
\ CUT's map: the new position of each word from CUT-FROM up to ASM-CP, -1 for
\ a cut word; ASM-CP's own cell holds the new end.
DYNAMIC-BUFFER CUT-MAP n

public

5 constant FX-DATA                  \ ADRP/ADD: DATA offset, resolved after final placement
6 constant FX-IMPORT                \ ADRP/LDR: import slot, resolved after cutting
7 constant FX-UNAVAILABLE           \ a target operation rejected if retained

\ Stack only: BR-EMIT reads BKIND and BBASE after it. Callers add records in
\ ascending site order (REFS).
: REF-TARGET+ ( n n n -- )                      \ ( site target kind -- )
   NREF @ 1 + REF-SITES-RESERVE
   NREF @ 1 + REF-TARGETS-RESERVE
   NREF @ 1 + REF-KINDS-RESERVE
   NREF @ REF-KINDS !
   NREF @ REF-TARGETS !
   NREF @ REF-SITES !
   NREF @ 1 + NREF ! ;

: REF+ ( n label n -- )
   {: site:n l:label kind:n :}
   site l LABEL>N kind REF-TARGET+ ;

\ Callers add spans in ascending order, as references.
: DATA-SPAN+ ( n n -- )                          \ ( first end -- )
   NSPAN @ 1 + SPAN-FIRSTS-RESERVE
   NSPAN @ 1 + SPAN-ENDS-RESERVE
   NSPAN @ SPAN-ENDS !
   NSPAN @ SPAN-FIRSTS !
   NSPAN @ 1 + NSPAN ! ;

: ARESET ( -- )
   CODE drop
   ICODE-TABS drop
   0 ASM-CP !
   0 NREF !  0 NSPAN !
   LITERAL-POOL:EMPTY ;

: CODE-BYTE+ ( ^u8 n -- ^u8 ) + ;

: CW@ ( n -- ^u8 )
   $4 * CODE swap CODE-BYTE+ ;

: ASM-CP? ( n -- )
   ASM-CP @ + CODE-CAP-WORDS > if s" icode: code buffer overflow" EXIT-STATUS:ENCODE die then ;
: EMITW ( n -- )
   I-W !
   1 ASM-CP?  ASM-CP @ CW@ {: ep:^ :}
   I-W @ >U8 ep c!  I-W @ $8 rshift >U8 ep 1 CODE-BYTE+ c!
   I-W @ $10 rshift >U8 ep 2 CODE-BYTE+ c!
   I-W @ $18 rshift >U8 ep 3 CODE-BYTE+ c!
   ASM-CP @ 1 + ASM-CP ! ;

\ Reserve an address pair for the main DATA segment: off is not a code label.
: DATA-ADDRESS, ( n n -- )
   {: reg:n off:n :}
   ASM-CP @ off FX-DATA REF-TARGET+
   reg 0 0 ENC-ADRP-ADD swap EMITW EMITW ;

\ A device import's original slot is an external reference. Its GOT
\ address is PC-relative, including before startup establishes x20.
: IMPORT-ADDRESS, ( n n -- )
   {: reg:n slot:n :}
   ASM-CP @ slot FX-IMPORT REF-TARGET+
   reg 0 ENC-ADRP EMITW
   reg reg 0 ENC-LDR EMITW ;

\ The target cannot implement this operation. It is a final-link
\ rejection, not an executable fallback. Unreachable code is still cut.
: UNAVAILABLE, ( n -- )
   ASM-CP @ swap FX-UNAVAILABLE REF-TARGET+
   $D4200000 EMITW ;

: PATCH ( n n -- )
   I-N ! I-W !
   I-N @ CW@ {: ep:^ :}
   I-W @ ep c@ or >U8 ep c!
   I-W @ $8 rshift ep 1 CODE-BYTE+ c@ or >U8 ep 1 CODE-BYTE+ c!
   I-W @ $10 rshift ep 2 CODE-BYTE+ c@ or >U8 ep 2 CODE-BYTE+ c!
   I-W @ $18 rshift ep 3 CODE-BYTE+ c@ or >U8 ep 3 CODE-BYTE+ c! ;
\ LBLP[label] is the label's word position, or -1 while unbound.
DYNAMIC-BUFFER LBLP n
variable NLBL
\ Fixups: FXS site word, FXN next slot (pending chain or free list), FXK
\ kind; FXH[label] heads its pending chain. A kind is checked before any change.
0 constant FX-B26                              \ B/BL: 26-bit word delta
1 constant FX-B19                              \ cond/CBZ/CBNZ: 19-bit word delta
2 constant FX-ADR                              \ ADR: 21-bit byte delta
3 constant FX-LOFF                             \ movz/movk pair: label byte offset
: FXS ( -- ^n ) 0 ICODE-TAB ;
: FXN ( -- ^n ) 1 ICODE-TAB ;
: FXK ( -- ^n ) 2 ICODE-TAB ;
DYNAMIC-BUFFER FXH n
variable NFX
variable FX-FREE
variable FX-NEW

: FX-INIT ( -- )
   -1 FX-FREE !
   0 FX-NEW ! ;

private

: ICODE-UNMAP ( ^a n -- )
   munmap 0 <> if s" icode: unmap failed" EXIT-STATUS:SYSTEM die then ;

: BUFFERS-RELEASE ( -- )
   LBLP-RELEASE FXH-RELEASE
   REF-SITES-RELEASE REF-TARGETS-RELEASE REF-KINDS-RELEASE CUT-MAP-RELEASE
   SPAN-FIRSTS-RELEASE SPAN-ENDS-RELEASE
   0 NREF !  0 NSPAN !  0 NLBL !  0 NFX !  FX-INIT ;

public

: ASM-INIT ( -- ) ARESET BUFFERS-RELEASE ;

\ Unmaps the window and the tables the assembler fills; the next emit maps again.
: ASM-RELEASE ( -- )
   CODE-A @ MATCH nullable
      none OF ENDOF
      some OF CODE-CAP-BYTES ICODE-UNMAP  NULLABLE:NONE CODE-A ! ENDOF
   ;MATCH
   ICODE-TAB-A @ MATCH nullable
      none OF ENDOF
      some OF ICODE-TAB-BYTES ICODE-UNMAP  NULLABLE:NONE ICODE-TAB-A ! ENDOF
   ;MATCH
   0 ASM-CP !  BUFFERS-RELEASE ;

: FX-FREE-BAD? ( -- bool )
   FX-NEW @ 0 <
   FX-NEW @ ICODE-TAB-CELLS > or
   FX-FREE @ -1 < or
   FX-FREE @ 0 >= if
      FX-FREE @ FX-NEW @ >= or
   else
      FX-NEW @ ICODE-TAB-CELLS >=
      NFX @ ICODE-TAB-CELLS < and or
   then ;

: FX? ( -- )
   NFX @ 0 < if s" icode: fixup count corrupt" EXIT-STATUS:ENCODE die then
   NFX @ ICODE-TAB-CELLS 1 - > if
      s" icode: out of fixups" EXIT-STATUS:ENCODE die
   then
   FX-FREE-BAD? if s" icode: fixup free list corrupt" EXIT-STATUS:ENCODE die then ;

: LBL ( -- label )
   NLBL @ dup 1 + LBLP-RESERVE
   dup 1 + FXH-RESERVE
   dup LBLP -1 swap !
   dup FXH -1 swap !
   dup 1 + NLBL ! >LABEL ;

: LABEL@ ( ^n -- label ) @ >LABEL ;

: LABEL! ( label ^n -- ) swap LABEL>N swap ! ;

: LBL-BOUND? ( label -- bool )
   LABEL>N LBLP @ 0 >= ;

: ?LBL-UNBOUND ( label -- )
   LBL-BOUND? if s" icode: label redefined" EXIT-STATUS:ENCODE die then ;

\ Records ascend by site: each is appended at ASM-CP or, by an adopting link, in
\ the object's order, and CUT keeps their order below its new end.
: REFS ( -- n ) NREF @ ;
: REF-SITE ( n -- n ) REF-SITES @ ;
: REF-TARGET ( n -- n ) REF-TARGETS @ ;
: REF-TARGET! ( n n -- ) REF-TARGETS ! ;
: REF-LABEL ( n -- label ) REF-TARGET >LABEL ;
: REF-KIND ( n -- n ) REF-KINDS @ ;
: REF-LABEL? ( n -- bool )
   REF-KIND dup FX-DATA <> over FX-IMPORT <> and swap FX-UNAVAILABLE <> and ;

\ Data spans ascend and never overlap.
: DATA-SPANS ( -- n ) NSPAN @ ;
: DATA-SPAN-FIRST ( n -- n ) SPAN-FIRSTS @ ;
: DATA-SPAN-END ( n -- n ) SPAN-ENDS @ ;

: FX-TAKE ( -- n )
   FX?
   FX-FREE @ 0 >= if
      FX-FREE @ dup cells FXN + @ FX-FREE !
   else
      FX-NEW @ dup 1 + FX-NEW !
   then
   NFX @ 1 + NFX ! ;

: FX-PUT ( n -- )
   dup FX-FREE @ swap cells FXN + !
   FX-FREE !
   NFX @ 1 - NFX ! ;

: FX-LINK ( n -- )
   I-W !
   I-LBL @ FXH @ I-W @ cells FXN + !
   I-W @ I-LBL @ FXH ! ;

: FX-KIND-OK? ( n -- bool )
   dup FX-B26 =
   over FX-B19 = or
   over FX-ADR = or
   swap FX-LOFF = or ;

: ?FX-KIND ( -- )
   I-KIND @ FX-KIND-OK? if exit then
   s" icode: invalid fixup kind" EXIT-STATUS:ENCODE die ;

: FX+ ( n label n -- )
   I-KIND ! LABEL>N I-LBL ! I-SITE !
   ?FX-KIND
   FX-TAKE I-W !
   I-SITE @ I-W @ cells FXS + !
   I-KIND @ I-W @ cells FXK + !
   I-W @ FX-LINK ;

\ ---- what a reach rejection names ----------------------------------------------
\ BR-EMIT, ADR, and FX-FILL set I-RSITE and I-RTARGET before FX-REACH, which
\ prints them in bytes when it rejects; FX-CLEAR's fixed distances always fit.
variable I-RSITE                    \ byte offset of the instruction under assembly
variable I-RTARGET                  \ byte offset it has to reach
variable I-RDELTA                   \ signed byte distance it would need
variable I-RLIMIT                   \ the field's exclusive bound, in bytes

$14 constant IDEC-CAP               \ -9223372036854775808: nineteen digits and a sign
$30 constant IDEC-ZERO
$2D constant IDEC-MINUS
create IDEC-BUF IDEC-CAP allot
variable IDEC-V                     \ magnitude left to render, never negative
variable IDEC-CY                    \ 1 while a negative value's borrowed +1 is pending
variable IDEC-NEG
variable IDEC-D
variable IDEC-N                     \ fill cursor: digits land backwards from the end

: IDEC-PUT ( n -- )
   IDEC-N @ 1 - IDEC-N !
   >U8 IDEC-BUF IDEC-N @ CODE-BYTE+ c! ;

\ MIN-N has no positive twin: a negative v renders from -(v+1) with a pending +1
\ carry, so `/` and `mod` see only non-negative values and the recovery seed and
\ the native engine render alike.
: IDEC-DIGIT ( -- )
   IDEC-V @ 10 mod IDEC-CY @ + IDEC-D !
   IDEC-D @ 10 = IF 0 IDEC-D ! ELSE 0 IDEC-CY ! THEN
   IDEC-D @ IDEC-ZERO + IDEC-PUT
   IDEC-V @ 10 / IDEC-V ! ;

: IDEC-SET ( n -- )
   IDEC-V !  IDEC-CAP IDEC-N !
   IDEC-V @ 0 < IF  0 IDEC-V @ 1 + -  IDEC-V !  1 IDEC-CY !  1 IDEC-NEG !
   ELSE  0 IDEC-CY !  0 IDEC-NEG !  THEN ;

: IDEC$ ( n -- str )
   IDEC-SET
   BEGIN IDEC-DIGIT  IDEC-V @ 0 = IDEC-CY @ 0 = and UNTIL
   IDEC-NEG @ 0 <> IF IDEC-MINUS IDEC-PUT THEN
   IDEC-BUF IDEC-N @ CODE-BYTE+  IDEC-CAP IDEC-N @ -  >str ;

\ `die` takes one span, so the line is composed first; separate writes would
\ interleave with other stderr output. Outgrowing IMSG-CAP is a rejection, not a
\ truncated line.
$20 constant IMSG-PREFIX-CAP        \ `icode: cond branch out of reach` is the longest
$8 constant IMSG-LABEL-CAP          \ ` target=` is the longest field label
4 constant IMSG-FIELDS
IMSG-PREFIX-CAP IMSG-FIELDS IMSG-LABEL-CAP IDEC-CAP + * + constant IMSG-CAP
create IMSG-BUF IMSG-CAP allot
variable IMSG-N
TYPED-VARIABLE IMSG-S str SCRATCH-ONLY
variable IMSG-V

: IMSG-A@ ( -- ^u8 ) IMSG-S @ STR:DATA ;
: IMSG-U@ ( -- n ) IMSG-S @ STR:LEN ;

: IMSG+ ( str -- )
   IMSG-S !
   \ Any source can call IMSG+, so the length is compared with the room left: in
   \ a sum, a length near the maximum cell wraps back under the capacity.
   IMSG-U@ 0 <  IMSG-U@ IMSG-CAP IMSG-N @ - >  or if
      s" icode: a reach rejection outgrew its own message buffer" EXIT-STATUS:ENCODE die
   then
   0 BEGIN dup IMSG-U@ < WHILE
      dup IMSG-A@ swap CODE-BYTE+ c@  IMSG-BUF IMSG-N @ CODE-BYTE+ c!
      IMSG-N @ 1 + IMSG-N !
      1 +
   REPEAT drop ;

: IMSG-FIELD ( str n -- )
   IMSG-V !  IMSG+  IMSG-V @ IDEC$ IMSG+ ;

: REACH-DIE ( str -- )
   0 IMSG-N !  IMSG+
   s"  site="   I-RSITE   @ IMSG-FIELD
   s"  target=" I-RTARGET @ IMSG-FIELD
   s"  delta="  I-RDELTA  @ IMSG-FIELD
   s"  limit="  I-RLIMIT  @ IMSG-FIELD
   IMSG-BUF IMSG-N @ >str EXIT-STATUS:ENCODE die ;

private

variable I-RKIND                    \ the fixup kind whose field must hold I-RDELTA
variable I-RBITS                    \ the field bits FX-BITS packs for I-RDELTA

\ I-RKIND's encoder's word for I-RDELTA xor its word for 0, into I-RBITS: catch
\ admits only a stack-preserving word. b.cond, cbz and cbnz share one field.
: FX-BITS ( -- )
   I-RKIND @ FX-B26 = if I-RDELTA @ ENC-B  0 ENC-B xor I-RBITS ! exit then
   I-RKIND @ FX-B19 = if 0 I-RDELTA @ ENC-CBZ  0 0 ENC-CBZ xor I-RBITS ! exit then
   I-RKIND @ FX-ADR = if 0 I-RDELTA @ ENC-ADR  0 0 ENC-ADR xor I-RBITS ! exit then
   s" icode: invalid fixup kind" EXIT-STATUS:ENCODE die ;


\ A distance the field cannot hold dies with REACH-DIE's report: E-A64EMIT-REACH
\ must not escape, since LBL, clears FXH before walking the chain FX-PATCH patches.
: FX-REACH ( n n -- n )                          \ ( bytes kind -- bits )
   I-RKIND !  I-RDELTA !
   ['] FX-BITS catch  dup 0= if drop I-RBITS @ exit then
   dup E-A64EMIT-REACH <> if throw then  drop
   I-RKIND @ FX-B26 = if
      REL26-HI $4 * I-RLIMIT !  s" icode: branch out of reach" REACH-DIE
   then
   I-RKIND @ FX-B19 = if
      REL19-HI $4 * I-RLIMIT !  s" icode: cond branch out of reach" REACH-DIE
   then
   ADR-HI I-RLIMIT !  s" icode: adr out of reach" REACH-DIE ;

public

\ LOFF, carries a label's non-negative byte offset from the code base in the two
\ 16-bit lanes of a movz/movk pair, not a delta: the reader adds the runtime code
\ base, so a label past ADR reach is still addressable. The window must fit
\ under LOFF-HI for the form to cover the buffer.
$10 constant MOVW-LANE-BITS         \ one movz/movk immediate lane
2 constant LOFF-LANES               \ the pair LOFF, emits
0 constant LOFF-LO                  \ inclusive: a code-buffer byte offset is never negative
1 LOFF-LANES MOVW-LANE-BITS * lshift constant LOFF-HI   \ exclusive: 2^32 bytes

: LOFF-OK? ( n -- bool )  dup LOFF-LO >=  swap LOFF-HI <  and ;

: ?LOFF ( n -- n )  dup LOFF-OK? if exit then
   s" icode: label offset out of reach" EXIT-STATUS:ENCODE die ;
\ BR-EMIT expects BBASE, the branch encoded with a zero delta, and BKIND.
variable BBASE  variable BKIND

: BR-EMIT ( label -- )
   ASM-CP @ over BKIND @ REF+
   LABEL>N I-LBL !
   I-LBL @ LBLP @  dup 0 < IF              \ pos on stack (0< isn't a standalone prim)
     drop  ASM-CP @ I-LBL @ >LABEL BKIND @ FX+  BBASE @ EMITW
   ELSE  dup $4 * I-RTARGET !  ASM-CP @ $4 * I-RSITE !
     ASM-CP @ - $4 *  BKIND @ FX-REACH  BBASE @ or EMITW  THEN ;

\ A branch base word is its asm.f encoder applied to a zero delta, so ENC-BCOND
\ and ENC-CBZ/ENC-CBNZ own the bit layout and screen the condition and register
\ before this layer folds the delta in.
: B, ( label -- )  0 ENC-B  BBASE !  FX-B26 BKIND !  BR-EMIT ;

: BL, ( label -- )  0 ENC-BL BBASE !  FX-B26 BKIND !  BR-EMIT ;

: BCOND, ( n label -- )
   LABEL>N I-LBL ! I-COND !  0 I-COND @ ENC-BCOND BBASE !  FX-B19 BKIND !  I-LBL @ >LABEL BR-EMIT ;

: CBZ, ( n label -- )
   LABEL>N I-LBL ! I-RD !  I-RD @ 0 ENC-CBZ BBASE !  FX-B19 BKIND !  I-LBL @ >LABEL BR-EMIT ;

: CBNZ, ( n label -- )
   LABEL>N I-LBL ! I-RD !  I-RD @ 0 ENC-CBNZ BBASE !  FX-B19 BKIND !  I-LBL @ >LABEL BR-EMIT ;


: ADR, ( n label -- )
   ASM-CP @ over FX-ADR REF+
   LABEL>N I-LBL ! I-RD !
   I-LBL @ LBLP @ dup 0 < IF
     drop  ASM-CP @ I-LBL @ >LABEL FX-ADR FX+  I-RD @ 0 ENC-ADR EMITW
   ELSE  dup $4 * I-RTARGET !  ASM-CP @ $4 * I-RSITE !
     ASM-CP @ - $4 *  FX-ADR FX-REACH  I-RD @ 0 ENC-ADR or EMITW  THEN ;


\ LOFF, is two words on either side of the label: a forward site reserves both
\ lanes before the offset is known, and a site's width may not depend on where
\ it was emitted. The base words come from MOVZHW and MOVKHW, as ADR,'s from
\ ENC-ADR.
: LOFF, ( n label -- )
   ASM-CP @ over FX-LOFF REF+
   LABEL>N I-LBL ! I-RD !
   I-LBL @ LBLP @ dup 0 < IF
     drop  ASM-CP @ I-LBL @ >LABEL FX-LOFF FX+
     I-RD @ 0 0 MOVZHW EMITW  I-RD @ 0 1 MOVKHW EMITW
   ELSE  $4 * ?LOFF I-X !
     I-RD @ I-X @ $FFFF and 0 MOVZHW EMITW
     I-RD @ I-X @ MOVW-LANE-BITS rshift $FFFF and 1 MOVKHW EMITW  THEN ;
variable LBI

private

variable FILL-KIND
variable FILL-SITE                  \ word position of the site's first word
variable FILL-TARGET                \ word position the site names

\ An FX-LOFF field holds the target's byte offset, not a delta, and both words
\ are patched after ?LOFF.
: FILL-LOFF ( -- )
   FILL-TARGET @ $4 * ?LOFF I-X !
   0 I-X @ $FFFF and 0 MOVZHW  FILL-SITE @ PATCH
   0 I-X @ MOVW-LANE-BITS rshift $FFFF and 1 MOVKHW  FILL-SITE @ 1 + PATCH ;

\ The target's byte offset, low 32 bits first, as DCQ, lays a cell.
: FILL-CELL ( -- )
   FILL-TARGET @ $4 * dup $FFFFFFFF and FILL-SITE @ PATCH
   $20 rshift FILL-SITE @ 1 + PATCH ;

\ A reach die precedes PATCH, so the failing site's words stay untouched.
: FX-FILL ( n n n -- )                           \ ( kind site target -- ), zero field
   FILL-TARGET ! FILL-SITE ! FILL-KIND !
   FILL-KIND @ FX-LOFF = if FILL-LOFF exit then
   FILL-KIND @ FX-CELL = if FILL-CELL exit then
   FILL-SITE @ $4 * I-RSITE !
   FILL-TARGET @ $4 * I-RTARGET !
   FILL-TARGET @ FILL-SITE @ - $4 *              \ bytes from the site to the target
   FILL-KIND @ FX-REACH
   FILL-SITE @ PATCH ;

: UNPATCH ( n n -- )                             \ ( mask pos -- ): clears the mask's bits
   I-N ! invert I-W !
   I-N @ CW@ {: ep:^ :}
   I-W @ ep c@ and >U8 ep c!
   I-W @ $8 rshift ep 1 CODE-BYTE+ c@ and >U8 ep 1 CODE-BYTE+ c!
   I-W @ $10 rshift ep 2 CODE-BYTE+ c@ and >U8 ep 2 CODE-BYTE+ c!
   I-W @ $18 rshift ep 3 CODE-BYTE+ c@ and >U8 ep 3 CODE-BYTE+ c! ;

\ A field's mask is its encoder's all-ones word xor its word for zero, as
\ FX-BITS derives bits: -4 bytes fills a branch field and -1 byte ADR's.
: FX-CLEAR ( n n -- )                            \ ( kind site -- )
   FILL-SITE ! FILL-KIND !
   FILL-KIND @ FX-LOFF = if
      0 $FFFF 0 MOVZHW  0 0 0 MOVZHW xor  FILL-SITE @ UNPATCH
      0 $FFFF 1 MOVKHW  0 0 1 MOVKHW xor  FILL-SITE @ 1 + UNPATCH  exit
   then
   FILL-KIND @ FX-CELL = if
      $FFFFFFFF FILL-SITE @ UNPATCH  $FFFFFFFF FILL-SITE @ 1 + UNPATCH  exit
   then
   FILL-KIND @ FX-ADR = if -1 FX-ADR FX-REACH FILL-SITE @ UNPATCH exit then
   -4 FILL-KIND @ FX-REACH FILL-SITE @ UNPATCH ;

public

\ A chain is not atomic: LBL, clears FXH first, and fixups patched before a
\ failing one keep their deltas and are freed.
: FX-PATCH ( -- )
   LBI @ cells FXK + @  LBI @ cells FXS + @  ASM-CP @  FX-FILL ;


: LBL, ( label -- )
   dup ?LBL-UNBOUND LABEL>N I-LBL !
   I-LBL @ FXH @ LBI !
   -1 I-LBL @ FXH !
   ASM-CP @ I-LBL @ LBLP !
   begin LBI @ 0 >= while
      FX-PATCH
      LBI @ cells FXN + @ I-N !
      LBI @ FX-PUT
      I-N @ LBI !
   repeat ;

\ The words at a BLR's return point that the crash handler reads: HINT #126
\ and #127, which run as NOPs and nothing else emits.
$D5032FDF constant FOREIGN-MARK
$D5032FFF constant EXEC-MARK

\ BLR to foreign code at x(n), then FOREIGN-MARK: a fetch fault from it dumps.
: FOREIGN-BLR, ( n -- )  ENC-BLR EMITW  FOREIGN-MARK EMITW ;

\ BLR to a passed execution token at x(n), inside an FPRIM's frame record,
\ then EXEC-MARK: a fetch fault from it names the primitive's caller.
: EXEC-BLR, ( n -- )  ENC-BLR EMITW  EXEC-MARK EMITW ;

private

variable CUT-FROM                   \ first word position of the region CUT edits
variable CUT-N                      \ kept range count
variable CUT-I
variable CUT-J
variable CUT-W
variable CUT-NEW                    \ next new word position
\ CUT stores the ranges before it reads them.
TYPED-VARIABLE CUT-RANGES nullable<n> SCRATCH-ONLY
: RANGES@ ( -- ^n )
   CUT-RANGES @ MATCH nullable
      none OF s" icode: the cut ranges were read outside CUT"
         EXIT-STATUS:INTERNAL die ENDOF
      some OF ENDOF
   ;MATCH ;
: RANGE-START ( n -- n ) 2 * cells RANGES@ swap + @ ;
: RANGE-END ( n -- n ) 2 * 1 + cells RANGES@ swap + @ ;
: MAP-CELL ( n -- ^n ) CUT-FROM @ - CUT-MAP ;
: DATA-REF? ( n -- bool ) REF-KINDS @ FX-DATA = ;
: REF-POS ( n -- n )
   dup REF-LABEL? 0= if drop -1 exit then
   REF-TARGETS @ LBLP @ ;

\ A position after the cut: itself outside [CUT-FROM, ASM-CP], else its map
\ cell, so an unbound label's -1 stays -1.
: >MOVED ( n -- n )
   dup CUT-FROM @ < if exit then
   dup ASM-CP @ > if exit then
   MAP-CELL @ ;

: SITE-KEPT? ( n -- bool ) >MOVED 0 >= ;

\ A range may start where the previous one ends.
: ?RANGES ( -- )
   CUT-N @ 0 <  CUT-FROM @ 0 < or if s" icode: cut ranges malformed" EXIT-STATUS:ENCODE die then
   CUT-FROM @ CUT-W !                            \ the previous range's end
   0 CUT-I !
   BEGIN CUT-I @ CUT-N @ < WHILE
      CUT-I @ RANGE-START CUT-W @ <
      CUT-I @ RANGE-START CUT-I @ RANGE-END >= or
      if s" icode: cut ranges malformed" EXIT-STATUS:ENCODE die then
      CUT-I @ RANGE-END CUT-W !
      CUT-I @ 1 + CUT-I !
   REPEAT
   CUT-W @ ASM-CP @ > if s" icode: cut ranges malformed" EXIT-STATUS:ENCODE die then ;


: MAP-BUILD ( -- )
   ASM-CP @ CUT-FROM @ - 1 + CUT-MAP-RESERVE
   CUT-FROM @ CUT-W !
   BEGIN CUT-W @ ASM-CP @ < WHILE  -1 CUT-W @ MAP-CELL !  CUT-W @ 1 + CUT-W !  REPEAT
   CUT-FROM @ CUT-NEW !
   0 CUT-I !
   BEGIN CUT-I @ CUT-N @ < WHILE
      CUT-I @ RANGE-START CUT-W !
      BEGIN CUT-W @ CUT-I @ RANGE-END < WHILE
         CUT-NEW @ CUT-W @ MAP-CELL !
         CUT-NEW @ 1 + CUT-NEW !  CUT-W @ 1 + CUT-W !
      REPEAT
      CUT-I @ 1 + CUT-I !
   REPEAT
   CUT-NEW @ ASM-CP @ MAP-CELL ! ;


\ LOFF, DLBL, and DATA/import address pairs each span two words.
: TWO-WORD? ( n -- bool )
   REF-KINDS @ dup FX-LOFF = over FX-CELL = or
   over FX-DATA = or swap FX-IMPORT = or ;

\ A site's two words are split when only one is kept: kept words stay adjacent.
: PAIR-SPLIT? ( n -- bool ) dup SITE-KEPT? swap 1 + SITE-KEPT? xor ;

\ Rejects a pending reference sited in the region (FXS holds its old site), a
\ kept reference naming cut code and a cut that splits a two-word reference.
: ?REFS ( -- )
   0 CUT-I !
   BEGIN CUT-I @ NREF @ < WHILE
      CUT-I @ REF-LABEL? if
         CUT-I @ REF-SITES @ CUT-FROM @ >=  CUT-I @ REF-POS 0 <  and if
            s" icode: a pending reference lies in the cut region" EXIT-STATUS:ENCODE die
         then
         CUT-I @ REF-SITES @ SITE-KEPT?  CUT-I @ REF-POS 0 >=  and
         CUT-I @ REF-POS >MOVED 0 <  and if
            s" icode: a kept reference names cut code" EXIT-STATUS:ENCODE die
         then
      then
      CUT-I @ TWO-WORD?  CUT-I @ REF-SITES @ PAIR-SPLIT?  and if
         s" icode: a cut splits a two-word reference" EXIT-STATUS:ENCODE die
      then
      CUT-I @ 1 + CUT-I !
   REPEAT ;

: SPAN-LAST ( n -- n ) SPAN-ENDS @ 1 - ;

\ A cut keeps a span whole or removes it whole: its first and last words are
\ both kept, the same distance apart, or both cut.
: SPAN-SPLIT? ( n -- bool )
   {: k:n :}
   k SPAN-FIRSTS @ {: a:n :}
   k SPAN-LAST {: z:n :}
   a SITE-KEPT? z SITE-KEPT? xor if true exit then
   a SITE-KEPT? 0= if false exit then
   z >MOVED  a >MOVED -  z a -  <> ;

: ?SPANS ( -- )
   NSPAN @ 0 ?do
      i SPAN-SPLIT? if
         s" icode: a cut splits a data span" EXIT-STATUS:ENCODE die
      then
   loop ;


: WORD-MOVE ( n n -- )                           \ ( from to -- ) word positions
   CW@ {: ep:^ :}  CW@ {: src:^ :}
   src c@ ep c!
   src 1 CODE-BYTE+ c@ ep 1 CODE-BYTE+ c!
   src 2 CODE-BYTE+ c@ ep 2 CODE-BYTE+ c!
   src 3 CODE-BYTE+ c@ ep 3 CODE-BYTE+ c! ;

\ Ascending order: every destination is at or below its source, so no word is
\ overwritten before it is read.
: CODE-MOVE ( -- )
   0 CUT-I !
   BEGIN CUT-I @ CUT-N @ < WHILE
      CUT-I @ RANGE-START CUT-W !
      BEGIN CUT-W @ CUT-I @ RANGE-END < WHILE
         CUT-W @ CUT-W @ MAP-CELL @ WORD-MOVE
         CUT-W @ 1 + CUT-W !
      REPEAT
      CUT-I @ 1 + CUT-I !
   REPEAT ;

\ Runs before LABEL-MOVE: REF-POS still reads a label's old position.
: REF-MOVE ( -- )
   0 CUT-I !  0 CUT-J !
   BEGIN CUT-I @ NREF @ < WHILE
      CUT-I @ REF-SITES @ SITE-KEPT? if
         CUT-I @ REF-SITES @ >MOVED CUT-J @ REF-SITES !
         CUT-I @ REF-TARGETS @ CUT-J @ REF-TARGETS !
         CUT-I @ REF-KINDS @ CUT-J @ REF-KINDS !
         CUT-J @ REF-POS 0 >= if
            CUT-J @ REF-KINDS @ CUT-J @ REF-SITES @ FX-CLEAR
            CUT-J @ REF-KINDS @ CUT-J @ REF-SITES @ CUT-J @ REF-POS >MOVED FX-FILL
         then
         CUT-J @ 1 + CUT-J !
      then
      CUT-I @ 1 + CUT-I !
   REPEAT
   CUT-J @ NREF ! ;

: SPAN-MOVE ( -- )
   0 CUT-J !
   NSPAN @ 0 ?do
      i SPAN-FIRSTS @ SITE-KEPT? if
         i SPAN-FIRSTS @ >MOVED CUT-J @ SPAN-FIRSTS !
         i SPAN-LAST >MOVED 1 + CUT-J @ SPAN-ENDS !
         CUT-J @ 1 + CUT-J !
      then
   loop
   CUT-J @ NSPAN ! ;

: LABEL-MOVE ( -- )
   0 CUT-I !
   BEGIN CUT-I @ NLBL @ < WHILE
      CUT-I @ LBLP @ >MOVED CUT-I @ LBLP !
      CUT-I @ 1 + CUT-I !
   REPEAT ;

public

\ Final DATA base and text base share the loader's slide. CUT has retained
\ and moved the recorded pairs; this pass needs no instruction search.
: DATA-BASE! ( n n -- )
   {: text:n data:n :}
   REFS 0 ?do
      i DATA-REF? if
         i REF-SITE {: site:n :}
         site CW@ c@ $1F and
         data i REF-TARGET + text site 4 * + ENC-ADRP-ADD
         $FFFFFFFF site UNPATCH
         $FFFFFFFF site 1+ UNPATCH
         site 1+ PATCH site PATCH
      then
   loop ;

\ The retained, compacted GOT slots are resolved at final placement.
\ ADRP/LDR share the image slide and do not need a main-region register.
: IMPORT-BASE! ( n n -- )
   {: text:n got:n :}
   REFS 0 ?do
      i REF-KIND FX-IMPORT = if
         i REF-SITE {: site:n :}
         site CW@ c@ $1F and {: reg:n :}
         got i REF-TARGET 8 * + {: addr:n :}
         reg addr 12 rshift text site 4 * + 12 rshift - ENC-ADRP
         reg reg addr $FFF and ENC-LDR
         $FFFFFFFF site UNPATCH
         $FFFFFFFF site 1+ UNPATCH
         site 1+ PATCH site PATCH
      then
   loop ;

\ CUT ( ranges count from -- ) keeps only the ranges' words of [from, ASM-CP),
\ moved down with their references and data spans; ranges: count ascending
\ [start, end) pairs.
: CUT ( ^n n n -- )
   CUT-FROM ! CUT-N ! NULLABLE:SOME CUT-RANGES !
   ?RANGES  MAP-BUILD  ?REFS  ?SPANS
   CODE-MOVE  REF-MOVE  SPAN-MOVE  LABEL-MOVE
   ASM-CP @ MAP-CELL @ ASM-CP ! ;

\ --- data layer ---
: DCQ, ( n -- )
   dup $FFFFFFFF and EMITW  $20 rshift EMITW ;   \ one 64-bit cell, LE

: DLBL, ( label -- )                                  \ cell = label's byte offset
   dup LABEL>N LBLP @ 0 < if s" icode: DLBL forward ref" EXIT-STATUS:ENCODE die then
   ASM-CP @ over FX-CELL REF+
   LABEL>N LBLP @ $4 * DCQ, ;
\ The run BYTES, lays, and the code byte it writes next, which BYTES-CAP sets.
TYPED-VARIABLE BY-ARG str SCRATCH-ONLY
TYPED-VARIABLE BYP nullable<u8> SCRATCH-ONLY
: BYP@ ( -- ^u8 )
   BYP @ MATCH nullable
      none OF s" icode: BYTES, wrote before BYTES-CAP"
         EXIT-STATUS:INTERNAL die ENDOF
      some OF ENDOF
   ;MATCH ;
: BYP+ ( -- ) BYP@ 1 CODE-BYTE+ NULLABLE:SOME BYP ! ;
: BYA@ ( -- ^u8 ) BY-ARG @ STR:DATA ;
: BYU@ ( -- n ) BY-ARG @ STR:LEN ;

: BYTES-CAP ( -- )
   BYU@ 3 + 4 / ASM-CP?
   ASM-CP @ $4 * CODE swap CODE-BYTE+ NULLABLE:SOME BYP ! ;

: BYTES-COPY ( -- )
   0 BEGIN dup BYU@ < WHILE
      dup BYA@ swap CODE-BYTE+ c@  BYP@ c!  BYP+  1 +
   REPEAT drop ;

: BYTES-PAD ( -- )
   BEGIN BYP@ CODE - 3 and 0 <> WHILE  0 BYP@ c!  BYP+  REPEAT ;

\ Each call is its own run, recorded as a data span: the bytes, then NUL pad to
\ the next word. A span written as one, such as a message and its newline, is
\ one call.
: BYTES, ( str -- )
   BY-ARG !
   BYTES-CAP
   BYTES-COPY
   BYTES-PAD
   ASM-CP @  BYP@ CODE - 4 /  dup ASM-CP !
   2dup < if DATA-SPAN+ else 2drop then ;

\ The bytes DATA-AFTER, lays at the label after the code unit that names them,
\ so no run of instructions holds them.
: DATA-AFTER ( label str -- ) {: lbl:label text:str :}
   lbl LABEL>N text LITERAL-POOL:ADD ;

\ At a code unit's end, where control cannot fall through: the data its code
\ named with DATA-AFTER.
: DATA-AFTER, ( -- )
   LITERAL-POOL:COUNT 0 ?do
      i LITERAL-POOL:AT {: lbl:n text:str :}
      lbl >LABEL LBL,  text BYTES,
   loop
   LITERAL-POOL:EMPTY ;

: ?DATA-LAID ( -- ) LITERAL-POOL:?LAID ;

\ --- 64-bit constant synthesis: minimal MOVZ/MOVN + MOVK chain. The stage2
\ fixpoint depends on this exact encoding policy. ---
variable LIT-CH  variable LFI  variable LCI

: CHUNK16 ( n n -- n )  $10 * rshift $FFFF and ;

: NZC ( n -- n )
   I-X !  0 LIT-CH !  0 BEGIN dup 4 < WHILE
     I-X @ over CHUNK16 0 <> IF LIT-CH @ 1 + LIT-CH ! THEN  1 + REPEAT drop  LIT-CH @ ;

: NFC ( n -- n )
   I-X !  0 LIT-CH !  0 BEGIN dup 4 < WHILE
     I-X @ over CHUNK16 $FFFF <> IF LIT-CH @ 1 + LIT-CH ! THEN  1 + REPEAT drop  LIT-CH @ ;

: MAX1 ( n -- n )  dup 1 < IF drop 1 THEN ;

: 1STNZ ( n -- n )
   I-X !  -1 LFI !  0 BEGIN dup 4 < WHILE
     LFI @ 0 < IF I-X @ over CHUNK16 0 <> IF dup LFI ! THEN THEN  1 + REPEAT drop
   LFI @ 0 < IF 0 ELSE LFI @ THEN ;

: 1STNF ( n -- n )
   I-X !  -1 LFI !  0 BEGIN dup 4 < WHILE
     LFI @ 0 < IF I-X @ over CHUNK16 $FFFF <> IF dup LFI ! THEN THEN  1 + REPEAT drop
   LFI @ 0 < IF 0 ELSE LFI @ THEN ;

: LITZ ( n n -- )
   I-X ! I-RD !  I-X @ 1STNZ LFI !
   I-RD @  I-X @ LFI @ CHUNK16  LFI @ MOVZHW EMITW
   0 LCI ! BEGIN LCI @ 4 < WHILE
     LCI @ LFI @ <> IF
      I-X @ LCI @ CHUNK16 LIT-CH !
      LIT-CH @ 0 <> IF I-RD @ LIT-CH @ LCI @ MOVKHW EMITW THEN THEN
     LCI @ 1 + LCI ! REPEAT ;

: LITN ( n n -- )
   I-X ! I-RD !  I-X @ 1STNF LFI !
   I-RD @  I-X @ LFI @ CHUNK16 invert $FFFF and  LFI @ MOVNHW EMITW
   0 LCI ! BEGIN LCI @ 4 < WHILE
     LCI @ LFI @ <> IF
      I-X @ LCI @ CHUNK16 LIT-CH !
      LIT-CH @ $FFFF <> IF I-RD @ LIT-CH @ LCI @ MOVKHW EMITW THEN THEN
     LCI @ 1 + LCI ! REPEAT ;

: LIT64, ( n n -- )
   I-X ! I-RD !
   I-X @ NFC MAX1  I-X @ NZC MAX1  < IF I-RD @ I-X @ LITN ELSE I-RD @ I-X @ LITZ THEN ;

\ Main-region references: desktop addresses are fixed; iOS carries a
\ recorded DATA offset to the final image link.
: MAIN-ADDRESS, ( n n -- )
   HB-TARGET-IOS? if DATA-ADDRESS, exit then
   DATA-VA + LIT64, ;

: ASM-LEN ( -- n )  ASM-CP @ $4 * ;

;using
;package
