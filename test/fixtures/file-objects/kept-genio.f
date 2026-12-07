\ kept-genio.f - a program built by tools/hb-build.f both as a stripped program
\ and with --repl: its top level keeps the terminal in TERM and a device in
\ OLD, then builds more devices than a chunk's entries, keeping the last in FAR.
\ MAIN closes TERM, a no-op, then builds a device and closes OLD and FAR,
\ which E-GENIO-STATE rejects.

require src/lib/error.f
require src/lib/genio-core.f

package FILE-OBJECTS-KEPT-GENIO
private
: NOTHING ( -- ) ;
: DROP-CHAR ( n -- ) drop ;
: NO-KEY ( -- n ) GENIO:E-IO throw ;
: READY? ( -- bool ) 0 0= ;
: NO-READ ( ^u8 n -- n ) {: a:^ u:n :} 0 ;
: DROP-BYTES ( str -- ) {: s:str :} ;
: NO-ACCEPT ( ^u8 n -- n ) {: a:^ u:n :} -1 ;

: BUILD ( -- GENIO:device )
   [: DROP-CHAR ;] [: NO-KEY ;] [: READY? ;] [: NO-READ ;]
   [: DROP-BYTES ;] [: NO-ACCEPT ;] [: NOTHING ;] [: NOTHING ;]
   [: NOTHING ;] 0 GENIO:DEVICE ;

TYPED-VARIABLE OLD GENIO:device
TYPED-VARIABLE FAR GENIO:device
TYPED-VARIABLE TERM GENIO:device

: BUILD-MANY ( -- )
   200 0 ?do BUILD FAR ! loop ;

BUILD OLD !
BUILD-MANY
GENIO:TERMINAL TERM !

\ The code closing a kept handle throws, 0 when it closes one.
: KEPT-CLOSE ( GENIO:device -- n ) {: dev:GENIO:device :}
   [: dev GENIO:CLOSE ;] catch {: code:n :}
   code E-GENIO-STATE = if ." genio rejected" cr else ." genio " code . cr then
   code ;

public
: CHECK ( -- )
   TERM @ GENIO:CLOSE  ." terminal kept" cr
   BUILD {: own:GENIO:device :}
   OLD @ KEPT-CLOSE  FAR @ KEPT-CLOSE  {: old:n far:n :}
   old 0<> far 0<> and if own GENIO:CLOSE then ;
;package

: MAIN ( -- ) FILE-OBJECTS-KEPT-GENIO:CHECK ;
