\ late.f - SRCLOC words that read a rejection, a dictionary cell or a lookup.
\ Part of package SRCLOC (src/core/srcloc.f). Loads after checker.f, where
\ those words exist, and before include.f, the first caller of SPELLED.

package SRCLOC
private
package LATE
;package

EXPORT CHECK:DICT-CELL@

public

\ The source bytes a nonempty s stands for: itself where a source holds it,
\ else the literal it copies where a source holds that; else empty.
: ORIGIN$ ( str -- str ) {: s:str :}
   s STR:LEN 0= IF s" " EXIT THEN
   s STR:DATA REJECTION:PLACES-IN? IF s EXIT THEN
   s LITERAL$ {: t:str :}
   t STR:LEN 0= IF s" " EXIT THEN
   t STR:DATA REJECTION:PLACES-IN? IF t EXIT THEN
   s" " ;

\ Whether record b enters where the record a, if any, does.
: SAME-ENTRY? ( nullable<n> ^n -- bool ) {: b:^ :}
   MATCH nullable
      none OF RES-FALSE ENDOF
      some OF 0 DICT-CELL@ b 0 DICT-CELL@ = ENDOF
   ;MATCH ;

\ Whether two lookups found words that enter at one place.
: SAME-WORD? ( nullable<n> nullable<n> -- bool )
   MATCH nullable
      none OF drop RES-FALSE ENDOF
      some OF SAME-ENTRY? ENDOF
   ;MATCH ;

\ The token read last and true when it finds the same word as w; else w and b
\ as given. A w of length 0 is spelled by no token. A note (LINKER's
\ NOTE-TABLE): a stripped program reads no source, so it skips the call and
\ keeps w and b, as a call that finds no token does.
: SPELLED ( str bool -- str bool ) {: w:str b:bool :}
   w STR:LEN 0= IF w b EXIT THEN
   TOKEN$ {: t:^ tu:n :}
   tu 0= IF w b EXIT THEN
   w scope-find drop drop drop
   t tu >str scope-find drop drop drop SAME-WORD?
   IF t tu >str 0 0= EXIT THEN
   w b ;
;package
