\ trusted-audit-test.f - property tests of the pointer-storage definers,
\ `parses:`, `parses-through:`, `names:`, `generates:` and `defer`, in
\ package TRUSTED-AUDIT-TEST. PROP:CHECK draws a valid or invalid use of
\ one of those forms; the program loads through evaluate-closed, and the
\ checker must accept the valid uses and reject the invalid ones.
\
\ `--dump DIR N SEED` writes DIR/tNNNNN.f, each program's first line
\ `\ model: accept` or `\ model: reject`. A later engine's verdict on that
\ corpus is the differential check against the engine that dumped it.
\
\ Each generated program ends in a throw, so a caught load gives back the
\ names the program defined.

require src/core/exit-status.f
require src/lib/error.f
require src/lib/string.f
require src/lib/fmt.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/string-option.f
require src/lib/test/assert.f
require src/lib/property.f
require src/os/script-argv.f

package TRUSTED-AUDIT-TEST

private

1001 constant UNDO-RC
400 constant CASES

TYPED-VARIABLE SRC-A ^u8
variable SRC-U
TYPED-VARIABLE ACCEPTED bool
TYPED-VARIABLE EXPECT bool
1024 constant TEXT-CAP
TEXT-CAP BUFFER: TEXT
variable TEXT-N

: TEXT$ ( -- str ) TEXT TEXT-N @ >str ;

: T0 ( -- ) 0 TEXT-N ! ;
: T+ ( str -- ) {: s:str :}
   TEXT-N @ s STR:LEN + TEXT-CAP > if E-STR-CAPACITY throw then
   s STR:DATA TEXT TEXT-N @ + s STR:LEN BYTE-COPY
   TEXT-N @ s STR:LEN + TEXT-N ! ;
: NL+ ( -- ) 10 >U8 TEXT TEXT-N @ + c!  TEXT-N @ 1+ TEXT-N ! ;

\ The rejection's throw code, 0 when the text loaded as a closed program.
\ The program's own UNDO-RC is the successful ending.
: LOAD-RC ( str -- n ) {: s:str :}
   s STR:LEN SRC-U !
   s STR:DATA SRC-A !
   REJECTION:CAPTURE
   [: SRC-A @ SRC-U @ >str evaluate-closed ;] catch {: rc:n :}
   REJECTION:BUFFER-OFF
   rc UNDO-RC = if 0 else rc then ;

: ACCEPTS? ( -- bool )
   TEXT$ LOAD-RC 0= ;

\ ---- generators -------------------------------------------------------------

\ Pointer storage: a declared cell, a table, or a head, used as its type
\ or as a scalar the declaration does not admit.
: GEN-PTR ( bool -- ) {: bad:bool :}
   6 PROP:RND% {: kind:n :}
   kind 0= if s" PTR-VARIABLE TA-P" T+ NL+ then
   kind 1 = if s" PERSISTED-PTR-VARIABLE TA-P" T+ NL+ then
   kind 2 = if s" 4 PTR-U8-TABLE TA-T" T+ NL+ then
   kind 3 = if s" 4 PERSISTED-PTR-U8-TABLE TA-T" T+ NL+ then
   kind 4 = if s" PTR-U8-TABLE-VARIABLE TA-H" T+ NL+ then
   kind 5 = if s" PERSISTED-PTR-U8-TABLE-VARIABLE TA-H" T+ NL+ then
   kind 2 < if
      s" create TA-C 8 allot" T+ NL+
      bad if
         s" 5 TA-P !" T+ NL+
      else
         s" TA-C TA-P ! TA-P @ drop" T+ NL+
      then
   then
   kind 2 =  kind 3 =  or if
      s" create TA-C 8 allot" T+ NL+
      bad if
         s" 5 TA-T 0 ptr-field !" T+ NL+
      else
         s" TA-C TA-T 0 ptr-field ! TA-T 0 ptr-field @ drop" T+ NL+
      then
   then
   kind 4 =  kind 5 =  or if
      s" 4 PTR-U8-TABLE TA-T" T+ NL+
      bad if
         s" 5 TA-H !" T+ NL+
      else
         s" TA-T TA-H ! TA-H @ drop" T+ NL+
      then
   then ;

: GEN-PARSES ( bool -- ) {: bad:bool :}
   s" : TA-R ( -- ) parse-name drop ;" T+ NL+
   bad if
      3 PROP:RND% {: v:n :}
      v 0= if s" parses: TA-NOPE 1" T+ NL+ then
      v 1 = if s" parses: TA-R -1" T+ NL+ then
      v 2 = if s" parses: TA-R 0" T+ NL+ then
   else
      s" parses: TA-R 1" T+ NL+
   then ;

: GEN-THROUGH ( bool -- ) {: bad:bool :}
   s\" : TA-B ( -- ) begin parse-name s\" ;TA\" STR:= until ;\n" T+
   bad if
      2 PROP:RND% 0= if
         s" parses-through: TA-NOPE 0 ( ;TA )" T+ NL+
      else
         s" parses-through: TA-B 0 ( )" T+ NL+
      then
   else
      s" parses-through: TA-B 0 ( ;TA )" T+ NL+
   then ;

: GEN-NAMES ( bool -- ) {: bad:bool :}
   bad if
      2 PROP:RND% 0= if
         s" names: TA-NOPE" T+ NL+
      else
         s" : TA-N ( n -- ) drop ;" T+ NL+
         s" names: TA-N" T+ NL+
      then
   else
      s" : TA-L ( str -- ) drop ;" T+ NL+
      s" names: TA-L" T+ NL+
   then ;

: GEN-GENERATES ( bool -- ) {: bad:bool :}
   bad if
      3 PROP:RND% {: v:n :}
      v 0= if s" generates: TA-NOWHERE ( -- n )" T+ NL+ then
      v 1 = if
         s" : TA-W ( -- ) ;" T+ NL+
         s" generates: TA-W ( -- )" T+ NL+
      then
      v 2 = if
         s" : TA-M ( -- ) create 0 , ;" T+ NL+
         s" generates: TA-M" T+ NL+
      then
   else
      s" : TA-M ( -- ) create 0 , ;" T+ NL+
      s" generates: TA-M ( -- ^n )" T+ NL+
   then ;

\ defer's cell is written by DEF-XT!; a mismatched `is` is the invalid use.
: GEN-DEFER ( bool -- ) {: bad:bool :}
   s" defer TA-D ( n -- n )" T+ NL+
   bad if
      s" : TA-GO ( -- ) [: drop ;] is TA-D ;" T+ NL+
   else
      s" : TA-GO ( -- ) [: 1 + ;] is TA-D ;" T+ NL+
   then ;

: GEN-CASE ( -- )
   T0
   6 PROP:RND% {: fam:n :}
   2 PROP:RND% 0= EXPECT !
   EXPECT @ 0= {: bad:bool :}
   fam 0= if bad GEN-PTR then
   fam 1 = if bad GEN-PARSES then
   fam 2 = if bad GEN-THROUGH then
   fam 3 = if bad GEN-NAMES then
   fam 4 = if bad GEN-GENERATES then
   fam 5 = if bad GEN-DEFER then
   s" 1001 throw" T+ NL+ ;

: AGREES? ( -- bool )
   GEN-CASE
   TEXT$ PROP:NOTE
   ACCEPTS? {: got:bool :}
   got if EXPECT @ else EXPECT @ 0= then if true exit then
   0 TEXT-N !
   EXPECT @ if
      s" rejected a use the form admits: " T+
   else
      s" accepted a use the form rejects: " T+
   then
   TEXT$ PROP:FAIL ;

\ ---- dump -------------------------------------------------------------------

64 constant PATH-CAP
PATH-CAP BUFFER: PATH
variable PATH-N

: PATH$ ( -- str ) PATH PATH-N @ >str ;

: P+ ( str -- ) {: s:str :}
   PATH-N @ s STR:LEN + PATH-CAP > if E-STR-CAPACITY throw then
   s STR:DATA PATH PATH-N @ + s STR:LEN BYTE-COPY
   PATH-N @ s STR:LEN + PATH-N ! ;

: PATH-MAKE ( str n -- ) {: dir:str at:n :}
   0 PATH-N !
   dir P+  s" /t" P+
   at 100000 + FMT:INT$ {: d:str :}
   d 1 d STR:LEN 1- STR:SLICE P+
   s" .f" P+ ;

: WRITE-CASE ( str n -- ) {: dir:str at:n :}
   GEN-CASE
   PROP:BUF-RESET
   s" \ model: " PROP:BUF+
   EXPECT @ if s" accept" PROP:BUF+ else s" reject" PROP:BUF+ then
   10 PROP:BUF-C+
   TEXT$ PROP:BUF+
   dir at PATH-MAKE
   PATH$ PROP:BUF$ FS:WRITE-ALL ;

: DUMP ( str n n -- ) {: dir:str count:n seed:n :}
   dir FS:MAKE-DIRS  seed PROP:SEED!
   count 0 ?do dir i WRITE-CASE loop
   s" trusted-audit: " type count FMT:.INT
   s"  programs" type cr ;

: ARG-N ( n -- n ) {: at:n :}
   at SCRIPT-ARGC >= if
      s" trusted-audit: a number must follow the flag"
      EXIT-STATUS:USAGE die
   then
   at SCRIPT-ARGV$ STR:>NUMBER? MATCH option
      none OF
         s" trusted-audit: not a number" EXIT-STATUS:USAGE die
      ENDOF
      some OF ENDOF
   ;MATCH ;

variable COUNT-ARG
variable SEED-ARG
variable DUMP-AT
TYPED-VARIABLE RUN PROP:config

: READ-ARGS ( -- )
   CASES COUNT-ARG !  PROP:DEFAULT-SEED SEED-ARG !  -1 DUMP-AT !
   SCRIPT-ARGC 0 ?do
      i SCRIPT-ARGV$ {: a:str :}
      a s" --count" STR:= if i 1+ ARG-N COUNT-ARG ! then
      a s" --seed" STR:= if i 1+ ARG-N SEED-ARG ! then
      a s" --dump" STR:= if i DUMP-AT ! then
   loop ;

: PROPERTIES ( -- )
   T-RESET
   COUNT-ARG @ RUN PROP-CONFIG:COUNT !
   SEED-ARG @ RUN PROP-CONFIG:SEED !
   s" trusted-audit: each drawn use is accepted or rejected as the form says"
   T-LABEL
   RUN [: AGREES? ;] PROP:CHECK TTRUE
   T-REPORT ;

public

: MAIN ( -- )
   READ-ARGS
   DUMP-AT @ 0< if PROPERTIES exit then
   DUMP-AT @ 1+ SCRIPT-ARGV$
   DUMP-AT @ 2 + ARG-N
   DUMP-AT @ 3 + ARG-N DUMP ;

;package

TRUSTED-AUDIT-TEST:MAIN
