\ Deterministic counterexamples driven by CHECK's public API.
require src/lib/property.f
require src/lib/fmt.f

package PROP-SHRINK-IDENTITY-CASE
private

TYPED-VARIABLE CONFIG PROP:config
variable SEEN?

: DRAW ( -- n )
   0 63 PROP:BETWEEN {: n:n :}
   s" n=" n PROP:NOTE-N n ;

\ The original seed draws 32. 8 is the smallest instance of ID 17;
\ each candidate gets different reason text, even for the same ID.
: NAMED ( -- bool )
   DRAW {: n:n :}
   n 8 >= if 17 n FMT:INT$ PROP:FAIL-AS then
   n 2 >= if 22 s" unrelated threshold" PROP:FAIL-AS then
   true ;

: THROWING ( -- bool )
   DRAW {: n:n :}
   n 8 >= if -2811 throw then
   n 2 >= if -2812 throw then
   true ;

: RETURNING-FALSE ( -- bool )
   DRAW {: n:n :}
   n 8 >= if false exit then
   n 2 >= if 66 s" unrelated throw" PROP:FAIL-AS then
   true ;

\ No draws: the next call after the original failure is its final replay.
: ORIGINAL ( -- )
   true SEEN? !
   s" original note" PROP:NOTE
   47 s" original diagnostic" PROP:FAIL-AS ;

: CHANGES ( -- bool )
   SEEN? @ 0= if ORIGINAL then
   s" foreign note" PROP:NOTE  48 s" foreign diagnostic" PROP:FAIL-AS ;

: DISAPPEARS ( -- bool )
   SEEN? @ 0= if ORIGINAL then
   s" foreign note" PROP:NOTE true ;

: RUN ( [ -- bool ] -- )
   {: p :}
   false SEEN? !
   CONFIG p PROP:CHECK if s" failed property reported success" 1 die then ;

: RETAKES ( -- bool )
   SEEN? @ 0= if ORIGINAL then
   DRAW drop
   s" same ID, new tape" PROP:NOTE
   47 s" altered replay diagnostic" PROP:FAIL-AS ;

: NESTED ( -- bool )
   CONFIG [: true ;] PROP:CHECK ;

: MAIN ( -- )
   1 CONFIG PROP-CONFIG:COUNT !
   1 CONFIG PROP-CONFIG:SEED !
   [: NAMED ;] RUN
   [: NAMED ;] RUN
   [: THROWING ;] RUN
   [: RETURNING-FALSE ;] RUN
   [: CHANGES ;] RUN
   [: DISAPPEARS ;] RUN
   [: RETAKES ;] RUN
   [: NESTED ;] RUN
   CONFIG [: true ;] PROP:CHECK 0= if s" CHECK did not return to plain mode" 1 die then ;

MAIN
;package
