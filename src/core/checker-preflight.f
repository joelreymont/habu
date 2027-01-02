\ checker-preflight.f - CHECKER-PREFLIGHT marks the immediate a completion
\ check must reject. A body token read as ordinary would hide that immediate.

package CHECKER-PREFLIGHT

PTR-VARIABLE TARGET-A
variable TARGET-U
variable ACTIVE

: TARGET-A@ ( -- ^u8 )
   TARGET-A @ ;

: TARGET-A! ( ^u8 -- )
   TARGET-A ! ;

EXPORT CHECK:BIND-TOK
EXPORT CHECK:CHECKER-FIND-USIG-SYM
EXPORT CHECK:CK-REC-WID
EXPORT CHECK:IMM-READS
EXPORT CHECK:TBLEN
EXPORT CHECK:TBYTE@
EXPORT CHECK:TI
EXPORT CHECK:TOK-IMM
EXPORT CHECK:TOK-REC
EXPORT CHECK:TOK-SYM
EXPORT CHECK:TOK-SYM-IMM?
: TAIL-WS? ( -- bool )
   TI @ BEGIN dup TBLEN @ < WHILE
      dup TBYTE@ 32 > IF drop RES-FALSE EXIT THEN
      1 +
   REPEAT
   drop RES-TRUE ;

: FORCED? ( str -- bool ) {: s:str :}
   ACTIVE @ 0= IF RES-FALSE EXIT THEN
   TAIL-WS? 0= IF RES-FALSE EXIT THEN
   s TARGET-A@ TARGET-U @ >str STR:=CI ;

;package

package CHECKER-PREFLIGHT
EXPORT CHECK:DICT-CELL@

\ Whether rec is an immediate primitive's record.
: PRIM-IMM? ( ^n -- bool ) {: rec:^ :}
   rec CK-REC-WID WL:PRIMITIVES <> IF RES-FALSE EXIT THEN
   rec CK-REC-FLAGS-SLOT DICT-CELL@ DNAME-IMM and 0 <> ;

: BODY-TOK? ( str -- bool ) {: s:str :}
   s FORCED? IF RES-TRUE EXIT THEN
   s BIND-TOK
   TOK-SYM @ {: sym:n :}
   sym CHECKER-FIND-USIG-SYM 0= IF
      TOK-REC @ MATCH nullable
         none OF RES-FALSE ENDOF
         some OF PRIM-IMM? ENDOF
      ;MATCH EXIT
   THEN
   s sym TOK-IMM @ IMM-READS 0 >= IF RES-FALSE EXIT THEN
   TOK-IMM @ sym TOK-SYM-IMM? ;

;package

package CHECKER-PREFLIGHT

: RESET ( -- )
   0 ACTIVE !
   NULL-PTR TARGET-A!  0 TARGET-U ! ;

\ Runs Q, the check of a text whose last token is the immediate TS, and
\ rejects TS there whatever the checker knows of it.
: WITH-TARGET ( str [ -- n ] -- n )
   {: ts:str q :}
   ts STR:DATA TARGET-A!  ts STR:LEN TARGET-U !
   -1 ACTIVE !
   q [: RESET ;] finally ;

;package
