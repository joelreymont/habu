\ build-items-definers.f - definers whose built words are rejected, and the
\ word that runs each one in a child case.

require src/lib/adt/nullable.f

package BITEM
private

: KW ( str -- ) EFFECT:KEYWORD ;
: GROUP ( -- n ) s" {:" KW  EFFECT:N EFFECT:LOCAL  s" :}" KW ;
: NUL ( -- EFFECT:type ) s" nullable" EFFECT:NAMED ;

\ : NAME ( -- ) l0 ; with the local outside a group.
: MAKE-STRAY ( str -- )
   EFFECT:EMPTY define-word  EFFECT:N EFFECT:LOCAL drop  postpone ; ;

\ : NAME ( -- n ) l9 ; with no local declared; UNREAD-OPEN leaves the word
\ open before its `;`.
: UNREAD-OPEN ( str -- )
   EFFECT:EMPTY EFFECT:N EFFECT:OUT define-word  9 EFFECT:LOCAL@ ;

\ : NAME ( n bool -- n ) if {: a:n :} a then {: b:n :} a ; with b in the
\ slot a's block left; ENDED-OPEN leaves the word open before its `;`.
: ENDED-OPEN ( str -- )
   EFFECT:EMPTY EFFECT:N EFFECT:IN s" bool" EFFECT:NAMED EFFECT:IN
   EFFECT:N EFFECT:OUT define-word
   s" if" KW  GROUP {: a:n :}  a EFFECT:LOCAL@  s" then" KW
   GROUP drop  a EFFECT:LOCAL@ ;
: MAKE-ENDED ( str -- ) ENDED-OPEN  postpone ; ;

\ : NAME ( n -- n ) {: a:n :} l-1 ; inside a's block.
: MAKE-LNEG ( str -- )
   EFFECT:EMPTY EFFECT:N EFFECT:IN EFFECT:N EFFECT:OUT define-word
   GROUP drop  -1 EFFECT:LOCAL@
   postpone ; ;

\ : NAME ( nullable<a> ... -- ) {: x:nullable<z> :} drop ... ; with 23
\ inputs, so the local's z is a 24th parameter.
: MAKE-WIDE ( str -- )
   EFFECT:EMPTY  23 0 ?do NUL EFFECT:IN loop  define-word
   s" {:" KW  NUL EFFECT:LOCAL drop  s" :}" KW
   22 0 ?do postpone drop loop
   postpone ; ;

\ TYPED-VARIABLE NAME [ nullable<a> ... -- ] with 24 parameters.
: MAKE-VWIDE ( str -- )
   EFFECT:EMPTY  24 0 ?do NUL EFFECT:IN loop  EFFECT:VARIABLE-OF ;

\ Drops what a quotation may do from its type, so the check admits an
\ immediate that runs it.
CAST: BARE ( [ -- renders nominal ] -- [ -- ] )

\ Each adds to the definition a text is compiling, which no immediate may.
public
: LOCAL-NOW ( -- ) EFFECT:N EFFECT:LOCAL drop ; immediate
: LOCAL-READ-NOW ( -- ) 0 EFFECT:LOCAL@ ; immediate
: LOCAL-BARE ( -- )
   [: EFFECT:N EFFECT:LOCAL drop ;] BARE execute ; immediate
: LOCAL-READ-BARE ( -- ) [: 0 EFFECT:LOCAL@ ;] BARE execute ; immediate

: ENDED-TEXT-GO ( -- ) s" BI-ENDED-TEXT" ENDED-OPEN ;
: UNREAD-GO ( -- ) s" BI-UNREAD-TEXT" UNREAD-OPEN ;
: WIDE-GO ( -- ) s" BI-WIDE" MAKE-WIDE ;
: VWIDE-GO ( -- ) s" BI-VWIDE" MAKE-VWIDE ;
: TEXT-GO ( -- ) s" : BI-TEXT ( -- ) BITEM:LOCAL-NOW ;" evaluate-closed ;
: TEXT-REF-GO ( -- )
   s" : BI-TEXT-REF ( -- ) BITEM:LOCAL-READ-NOW ;" evaluate-closed ;
: BARE-GO ( -- ) s" : BI-BARE ( -- ) BITEM:LOCAL-BARE ;" evaluate-closed ;
: BARE-REF-GO ( -- )
   s" : BI-BARE-REF ( -- ) BITEM:LOCAL-READ-BARE ;" evaluate-closed ;
: ENDED-GO ( -- ) s" BI-ENDED" MAKE-ENDED ;
: STRAY-GO ( -- ) s" BI-STRAY" MAKE-STRAY ;
: LNEG-GO ( -- ) s" BI-LNEG" MAKE-LNEG ;

;package
