\ t0-place.f - unit placement for the tier 0 emitters, part PLACE of package
\ COMP.
\
\ An emitter appends the open unit's body to RAW and files each site it must
\ find again at its raw offset, HERE-OFF. CLOSE appends the placed unit to OUT:
\ its head, then the body with RELAX's insertions. PRO+ inserts a prologue,
\ which makes the frame, before the instruction emitted next: a unit files one
\ at its start unless its target makes the frame on its paths (src/habu/t0-emit.f
\ THE FRAME), which file one where FRAME-MADE turns true. EPI+ inserts an
\ epilogue, which ends the frame, before the way out emitted next or where
\ FRAME-MADE turns false. BR+ files a branch, whose placeholder is its hole,
\ and MARK and RESOLVE file the labels branches land on. When a branch lands on
\ a unit's first placed instruction and the unit has a frame, CLOSE puts a NOP
\ first: a breakpoint on the unit fires once per call, not on each arrival.
\
\ A native target's cells, lowest first: env cell, record cells, slots
\ (REC-OFF, SLOT-OFF), from a base the target places; Wasm's slots are locals.
\ An emitter files each slot store with STORE-SITE and each slot load with
\ LOAD-SITE. CLOSE cuts the stores of a slot no load in the unit reads, and ends
\ the frame, FRAME-CELLS, after the highest slot one reads: a slot no load reads
\ costs no store.
\
\ Who calls what. The seam's cells hold OPEN, QUOT-OPEN, UNIT-OPEN, BYTES,
\ SLOTS and REC-CELLS!, and its close cells CLOSE or a target word that ends
\ the unit's code and calls CLOSE. From OPEN or a unit's start until CLOSE the
\ emitter's operations write RAW, ENV and their branches' BR-FORM and BR-ARG,
\ and call the other words; after the last CLOSE they may write OUT and append
\ to it. The target's hooks run in this file only, UNIT-RESET at a unit's
\ start, ADR-PUT in QUOT-OPEN and CLOSE, and the rest in CLOSE.

require src/lib/heap.f
require src/lib/vector.f
require src/compiler/native/relax.f
require src/habu/t0-emit.f
require src/habu/t0-label.f

package COMP
package PLACE
public

\ ---- the target's hooks ------------------------------------------------------
\ UNIT-RESET clears the target's own state. HEAD appends the code that starts
\ a unit whose machine frame is n bytes; it runs once the frame is final,
\ before the body is sized, and may patch RAW and set its cuts. PROLOGUE and
\ EPILOGUE append the code that makes and ends that frame, inserted at each
\ PRO+ and EPI+. NOP appends one no-op instruction, on a target whose frame
\ can be made after a unit's start. The rest take placed offsets in OUT:
\ UNIT-PUT writes the call, or the tail branch when its flag is true, at the
\ first n to the unit at the second, ADR-PUT puts the quotation address at the
\ first n to the second, and BRANCH-PUT writes branch k
\ ( k at to ). BRANCH-LEN ( k d ) answers the bytes branch k takes beyond its
\ placeholder, d the distance from the placeholder's start to the target.
ARCHES TYPED-BUFFER UNIT-RESET-XT [ -- ]
ARCHES TYPED-BUFFER HEAD-XT [ n ^VEC:vector<u8> -- ]
ARCHES TYPED-BUFFER PROLOGUE-XT [ n ^VEC:vector<u8> -- ]
ARCHES TYPED-BUFFER EPILOGUE-XT [ n ^VEC:vector<u8> -- ]
ARCHES TYPED-BUFFER NOP-XT [ ^VEC:vector<u8> -- ]
ARCHES TYPED-BUFFER UNIT-PUT-XT [ n n bool -- ]
ARCHES TYPED-BUFFER ADR-PUT-XT [ n n -- ]
ARCHES TYPED-BUFFER BRANCH-LEN-XT [ n n -- n ]
ARCHES TYPED-BUFFER BRANCH-PUT-XT [ n n n -- ]

\ ---- the emission ------------------------------------------------------------
variable ENV                          \ 1 when this unit keeps a record's address
DYNAMIC-BUFFER BR-FORM n              \ the open unit's branches: the target's form,
DYNAMIC-BUFFER BR-ARG n               \ and the form's condition or register

private

\ Each vector is made on its first read.
TYPED-VARIABLE RAW-V nullable<VEC:vector<u8>> SCRATCH-ONLY \ the open unit's body
TYPED-VARIABLE OUT-V nullable<VEC:vector<u8>> SCRATCH-ONLY \ the closed units, BYTES
TYPED-VARIABLE PRO-V nullable<VEC:vector<u8>> SCRATCH-ONLY \ the open unit's prologue, built at CLOSE
TYPED-VARIABLE EPI-V nullable<VEC:vector<u8>> SCRATCH-ONLY \ the open unit's epilogue, built at CLOSE

\ The vector c holds, made when it holds none.
: MADE ( ^nullable<VEC:vector<u8>> -- ^VEC:vector<u8> )
   {: c:^ :}
   c @ MATCH nullable
      none OF HEAP:ALLOCATOR 0 [type] u8 VEC:NEW
         dup NULLABLE:SOME c ! ENDOF
      some OF ENDOF
   ;MATCH ;

: PRO ( -- ^VEC:vector<u8> ) PRO-V MADE ;
: EPI ( -- ^VEC:vector<u8> ) EPI-V MADE ;

public

: RAW ( -- ^VEC:vector<u8> ) RAW-V MADE ;
: OUT ( -- ^VEC:vector<u8> ) OUT-V MADE ;

private

variable NSTORE
DYNAMIC-BUFFER STORE-CUT n            \ the open unit's slot stores: their cut,
DYNAMIC-BUFFER STORE-SLOT n           \ slot and bytes
DYNAMIC-BUFFER STORE-LEN n
variable NREAD                        \ READ's cells this unit may have set
DYNAMIC-BUFFER READ n                 \ slot -> nonzero once a load reads it
variable BODY-AT                      \ OUT offset of the closing unit's raw offset 0
variable NUNIT                        \ units begun in this emission
variable NPEND
DYNAMIC-BUFFER PEND-AT n              \ the open unit's address sites: raw first
DYNAMIC-BUFFER PEND-KIND n            \ byte, kind, target
DYNAMIC-BUFFER PEND-TO n
variable NPCALL
DYNAMIC-BUFFER PCALL-AT n             \ the open unit's call and tail sites: raw
DYNAMIC-BUFFER PCALL-KIND n           \ first byte, kind, target, loc
DYNAMIC-BUFFER PCALL-TO n
DYNAMIC-BUFFER PCALL-LOC n
variable NUSITE
DYNAMIC-BUFFER USITE-AT n             \ the open unit's sites calling a unit: raw
DYNAMIC-BUFFER USITE-UNIT n           \ first byte, unit, and whether a tail branch
DYNAMIC-BUFFER USITE-TAIL bool
variable NFWD
DYNAMIC-BUFFER FWD-AT n               \ closed units' such sites to a unit not begun:
DYNAMIC-BUFFER FWD-UNIT n             \ placed first byte, unit, tail flag
DYNAMIC-BUFFER FWD-TAIL bool
DYNAMIC-BUFFER QUOT-SITE n            \ the address in OUT that names each unit

: SLOT ( -- n ) EMIT-SELECTED ;

: UNIT-RESET ( -- ) SLOT UNIT-RESET-XT @ execute ;
: HEAD ( n ^VEC:vector<u8> -- ) SLOT HEAD-XT @ execute ;
: PROLOGUE ( n ^VEC:vector<u8> -- ) SLOT PROLOGUE-XT @ execute ;
: EPILOGUE ( n ^VEC:vector<u8> -- ) SLOT EPILOGUE-XT @ execute ;
: NOP ( ^VEC:vector<u8> -- ) SLOT NOP-XT @ FILLED execute ;
: UNIT-PUT ( n n bool -- ) SLOT UNIT-PUT-XT @ execute ;
: ADR-PUT ( n n -- ) SLOT ADR-PUT-XT @ execute ;
: BRANCH-LEN ( n n -- n ) SLOT BRANCH-LEN-XT @ execute ;
: BRANCH-PUT ( n n n -- ) SLOT BRANCH-PUT-XT @ execute ;

public

: HERE-OFF ( -- n ) RAW VEC:COUNT ;
: OUT-OFF ( -- n ) OUT VEC:COUNT ;

\ ---- the open unit's sites ---------------------------------------------------
\ Each site is at the raw offset of its instruction's first byte.
: PEND+ ( n n n -- ) {: at:n kind:n to:n :}
   NPEND @ {: k:n :}
   k 1 + PEND-AT-RESERVE  k 1 + PEND-KIND-RESERVE  k 1 + PEND-TO-RESERVE
   at k PEND-AT !  kind k PEND-KIND !  to k PEND-TO !
   k 1 + NPEND ! ;

: PCALL+ ( n n n n -- ) {: at:n kind:n to:n loc:n :}
   NPCALL @ {: k:n :}
   k 1 + PCALL-AT-RESERVE  k 1 + PCALL-KIND-RESERVE
   k 1 + PCALL-TO-RESERVE  k 1 + PCALL-LOC-RESERVE
   at k PCALL-AT !  kind k PCALL-KIND !  to k PCALL-TO !  loc k PCALL-LOC !
   k 1 + NPCALL ! ;

: UNIT+ ( n n bool -- ) {: at:n u:n tail:bool :}
   NUSITE @ {: k:n :}
   k 1 + USITE-AT-RESERVE  k 1 + USITE-UNIT-RESERVE  k 1 + USITE-TAIL-RESERVE
   at k USITE-AT !  u k USITE-UNIT !  tail k USITE-TAIL !
   k 1 + NUSITE ! ;

\ The prologue and the epilogue go in before the instruction emitted next.
: PRO+ ( -- ) HERE-OFF RELAX:PRO+ ;
: EPI+ ( -- ) HERE-OFF RELAX:FIXED+ ;

\ A branch of the form and its argument to head to, -1 until RESOLVE, with a
\ placeholder of hole bytes, above 0, appended for BRANCH-PUT to write.
: BR+ ( n n n n -- LABEL:branch ) {: form:n arg:n to:n hole:n :}
   HERE-OFF -1 hole RELAX:BRANCH+ {: k:n :}
   to 0 >= if to k RELAX:TO! then
   k 1 + BR-FORM-RESERVE  k 1 + BR-ARG-RESERVE
   form k BR-FORM !  arg k BR-ARG !
   RAW HERE-OFF hole + VEC:ENSURE-N
   k LABEL:>BRANCH ;

: RESOLVE ( LABEL:branch -- ) HERE-OFF RELAX:LABEL+ swap LABEL:BRANCH>N RELAX:TO! ;

: MARK ( -- LABEL:head ) HERE-OFF RELAX:LABEL+ LABEL:>HEAD ;

\ ---- the frame ---------------------------------------------------------------
variable FRAME-CELLS                  \ the unit's slot cells
variable REC-CELLS                    \ the unit's record cells

: SLOTS ( n -- ) {: k:n :}
   k FRAME-CELLS @ > if k FRAME-CELLS ! then ;

\ The offset of record cell n, and of slot k, from the base of the cells CLOSE sizes.
: REC-OFF ( n -- n ) ENV @ + CELL * ;
: SLOT-OFF ( n -- n ) REC-CELLS @ + REC-OFF ;

\ A record or env cell placed after the body began would move the offsets
\ already emitted.
: BODY-EMPTY ( -- ) HERE-OFF 0 <> if E-T0-UNIT throw then ;

: REC-CELLS! ( n -- ) BODY-EMPTY  REC-CELLS ! ;

\ A store of slot k emitted from raw offset at to here.
: STORE-SITE ( n n -- ) {: k:n at:n :}
   NSTORE @ {: c:n :}
   c 1 + STORE-CUT-RESERVE  c 1 + STORE-SLOT-RESERVE  c 1 + STORE-LEN-RESERVE
   HERE-OFF RELAX:CUT+ c STORE-CUT !
   k c STORE-SLOT !  HERE-OFF at - c STORE-LEN !
   c 1 + NSTORE ! ;

\ A load of slot k.
: LOAD-SITE ( n -- ) {: k:n :}
   k 1 + NREAD @ > if
      k 1 + READ-RESERVE
      k 1 + NREAD @ ?do 0 i READ ! loop
      k 1 + NREAD !
   then
   1 k READ ! ;

\ Whether a load reads slot k: CLOSE cuts the stores of a slot none reads.
: READ? ( n -- bool ) {: k:n :}
   k NREAD @ < if k READ @ 0 <> exit then
   false ;

private

: CUT-UNREAD ( -- )
   NSTORE @ 0 ?do
      i STORE-SLOT @ READ? 0= if  i STORE-LEN @  i STORE-CUT @  RELAX:CUT!  then
   loop
   0 NREAD @ 0 ?do i READ? if drop i 1 + then loop
   FRAME-CELLS @ min FRAME-CELLS ! ;

: FRAME-BYTES ( -- n )
   ENV @ REC-CELLS @ + FRAME-CELLS @ + CELL * 15 + 15 invert and ;

\ Where the instruction at raw offset x lands in OUT, and where branch k lands.
: PLACED ( n -- n ) RELAX:PLACED BODY-AT @ + ;

: TARGET ( n -- n ) RELAX:TARGET BODY-AT @ + ;

\ Whether a branch lands on the body's first placed instruction.
: FIRST-LANDED? ( -- bool )
   false  RELAX:BRANCHES 0 ?do  i RELAX:TARGET 0= or  loop ;

\ ---- the closed unit's sites -------------------------------------------------
: FILE-ADDR ( n n n -- ) {: at:n kind:n to:n :}
   kind ADDR-QUOT-KIND = if
      \ Unit 0, the emission's entry at OUT's start, and the unit being
      \ closed have begun, so no QUOT-OPEN is left to put a site naming them.
      to 0=  to NUNIT @ 1- =  or if at to EMIT-UNIT ADR-PUT exit then
      to 1 + QUOT-SITE-RESERVE  at to QUOT-SITE ! exit
   then
   at kind to EMIT-ADDR-SITE+ ;

: FILE-ADDRS ( -- )
   NPEND @ 0 ?do
      i PEND-AT @ PLACED  i PEND-KIND @  i PEND-TO @  FILE-ADDR
   loop ;

: FILE-CALLS ( -- )
   NPCALL @ 0 ?do
      i PCALL-AT @ PLACED  i PCALL-KIND @  i PCALL-TO @  i PCALL-LOC @
      EMIT-CALL-SITE+
   loop ;

: FWD+ ( n n bool -- ) {: at:n u:n tail:bool :}
   NFWD @ {: k:n :}
   k 1 + FWD-AT-RESERVE  k 1 + FWD-UNIT-RESERVE  k 1 + FWD-TAIL-RESERVE
   at k FWD-AT !  u k FWD-UNIT !  tail k FWD-TAIL !
   k 1 + NFWD ! ;

\ A site to a unit begun is written now, one to a later unit when it begins.
: PUT-UNITS ( -- )
   NUSITE @ 0 ?do
      i USITE-AT @ PLACED  i USITE-UNIT @  i USITE-TAIL @ {: at:n u:n tail:bool :}
      u NUNIT @ < if at  u EMIT-UNIT  tail UNIT-PUT else at u tail FWD+ then
   loop ;

: PUT-FORWARD ( -- )
   NFWD @ 0 ?do
      i FWD-UNIT @ NUNIT @ = if  i FWD-AT @  OUT-OFF  i FWD-TAIL @  UNIT-PUT  then
   loop ;

: PUT-BRANCHES ( -- )
   RELAX:BRANCHES 0 ?do
      i  i RELAX:BR-AT @ PLACED  i TARGET  BRANCH-PUT
   loop ;

: UNIT-BEGIN ( -- )
   PUT-FORWARD
   RAW 0 VEC:RESIZE
   OUT-OFF EMIT-UNIT+
   NUNIT @ 1 + NUNIT !
   0 FRAME-CELLS !  0 REC-CELLS !  0 ENV !
   0 NPEND !  0 NPCALL !  0 NUSITE !  0 NSTORE !  0 NREAD !  RELAX:RESET
   FRAME-MADE @ if PRO+ then
   UNIT-RESET ;

public

\ ---- the units ---------------------------------------------------------------
: OPEN ( -- )
   OUT 0 VEC:RESIZE
   0 NUNIT !  0 NFWD !
   LABEL:RESET
   UNIT-BEGIN ;

\ Point unit n's address, in a closed unit of OUT, at the offset the unit
\ begins at.
: QUOT-OPEN ( n -- )
   {: n:n :}
   n NUNIT @ <> if E-T0-UNIT throw then
   n QUOT-SITE @ OUT-OFF ADR-PUT
   UNIT-BEGIN ;

: UNIT-OPEN ( -- ) UNIT-BEGIN ;

: CLOSE ( -- )
   CUT-UNREAD
   FRAME-BYTES {: bytes:n :}
   bytes OUT HEAD
   PRO 0 VEC:RESIZE  bytes PRO PROLOGUE
   EPI 0 VEC:RESIZE  bytes EPI EPILOGUE
   PRO VEC:COUNT  EPI VEC:COUNT  ['] BRANCH-LEN RELAX:SIZE
   PRO VEC:COUNT 0<>  FIRST-LANDED? and if OUT NOP then
   OUT-OFF BODY-AT !
   RAW OUT PRO VEC:BYTES EPI VEC:BYTES RELAX:COPY
   FILE-ADDRS FILE-CALLS PUT-UNITS PUT-BRANCHES ;

: BYTES ( -- str ) OUT VEC:BYTES ;

;package
;package
