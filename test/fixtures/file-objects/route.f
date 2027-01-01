\ A top-level device receives its build's bytes and an initial user value.
\ Program entry must start on the terminal, with fresh user variables.
require src/lib/genio-core.f
require src/lib/task.f

package FILE-OBJECTS-ROUTE
private
variable N
TASK:+USER U n
TYPED-VARIABLE D GENIO:device

: NOTHING ( -- ) ;
: ADD-CHAR ( n -- ) drop 1 N +! ;
: NO-KEY ( -- n ) 0 ;
: NOT-READY ( -- bool ) false ;
: NO-READ ( ^u8 n -- n ) {: a:^ u:n :} 0 ;
: NO-ACCEPT ( ^u8 n -- n ) {: a:^ u:n :} -1 ;
: ADD-BYTES ( str -- ) str> nip N +! ;
: BUILD ( -- GENIO:device )
   [: ADD-CHAR ;] [: NO-KEY ;] [: NOT-READY ;] [: NO-READ ;]
   [: ADD-BYTES ;] [: NO-ACCEPT ;] [: NOTHING ;] [: NOTHING ;] [: NOTHING ;]
   0 GENIO:DEVICE ;
BUILD D !
D @ GENIO:OUTPUT!
s" xyz" type
7 U !

: TO-D ( -- ) D @ GENIO:OUTPUT! s" abc" type ;
public
: RUN ( -- )
   ." seen" cr U @ . N @ .
   [: TO-D ;] catch {: code:n :} GENIO:TERMINAL GENIO:OUTPUT!
   code E-GENIO-STATE = if ." rejected" cr else code . then
   N @ . ;
;package
