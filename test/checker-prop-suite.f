\ checker-prop-suite.f - property tests of the type and stack-effect
\ checker, package CHECKER-PROP-TEST. CHECKER-PROP-GEN draws the
\ programs. An in-process closed text judges accept and reject;
\ `hb --check --json` judges warm against cold.
\
\ P-ASSOC: both associations of three words get one verdict.
\ P-ALPHA: renaming type and row variables keeps the verdict and
\ the error code. P-WARM: a second `--check --json` of the same
\ file writes the same bytes as the first. P-SOUND: a well-typed
\ program is accepted and an injected defect is rejected with the
\ expected code.
\
\ Run: bin/hb --load test/checker-prop-suite.f
\   [-- --count N --seed S --stress]
\ The gate default is a few hundred cases. `--stress` runs 5000.
\ `-- --dump DIR N SEED` writes N programs as DIR/cNNNNN.f and
\ runs no property. The differential runner is
\ test/checker-prop-diff.f.

require src/core/exit-status.f
require src/lib/error.f
require src/lib/string.f
require src/lib/string-option.f
require src/lib/fmt.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/test/assert.f
require src/lib/property.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/json.f
require src/lib/jsonl.f
require src/lib/process.f
require src/lib/process-command.f
require src/lib/json/value.f
require src/lib/engine-candidate.f
require src/lib/time.f
require src/lib/adt/option.f
require test/checker-prop-gen.f

package CHECKER-PROP-TEST

private

256 constant CASES
5000 constant STRESS-CASES
24 constant WARM-CASES
5000 constant WARM-STRESS

TYPED-VARIABLE HELD [ -- renders ]
1001 constant UNDO-RC

PTR-VARIABLE SRC-A
variable SRC-U
TYPED-VARIABLE ACCEPTED bool

64 constant CODE-CAP
CODE-CAP BUFFER: CODE
variable CODE-N
CODE-CAP BUFFER: HOLD
variable HOLD-N

PATH-CAP BUFFER: DIR
variable DIR-U
PATH-CAP BUFFER: PATH
variable PATH-U
PATH-CAP BUFFER: NAME
variable NAME-N
8192 constant DUMP-CAP
DUMP-CAP BUFFER: DUMP-BUF
variable DUMP-N

DYNAMIC-BUFFER ERR-A u8
DYNAMIC-BUFFER ERR-B u8
variable ERR-A-U
variable ERR-B-U
TYPED-VARIABLE SAME bool

: DIR$ ( -- str ) DIR DIR-U @ >str ;
: PATH$ ( -- str ) PATH PATH-U @ >str ;
: NAME$ ( -- str ) NAME NAME-N @ >str ;
: CODE$ ( -- str ) CODE CODE-N @ >str ;
: HOLD$ ( -- str ) HOLD HOLD-N @ >str ;
: ERR-A$ ( -- str ) 0 ERR-A ERR-A-U @ >str ;
: ERR-B$ ( -- str ) 0 ERR-B ERR-B-U @ >str ;

public
\ Public only so TRIAL's closed text can reach it.
: RUN-HELD ( -- )
   HELD @ execute  UNDO-RC throw ;
private

: TRIAL ( [ -- renders ] -- )
   HELD !
   [: s" CHECKER-PROP-TEST:RUN-HELD" evaluate-closed ;] catch
   dup UNDO-RC = if drop else throw then ;

: CODE! ( str -- ) {: s:str :}
   s STR:LEN CODE-CAP min {: n:n :}
   s STR:DATA CODE n BYTE-COPY  n CODE-N ! ;

: HOLD! ( -- )
   CODE$ STR:LEN {: n:n :}
   CODE HOLD CODE-N @ BYTE-COPY  n HOLD-N ! ;

: CODE-FROM-DIAG ( str -- ) {: s:str :}
   0 CODE-N !
   s STR:LEN 6 < if exit then
   s STR:LEN 5 - 0 ?do
      s i 6 STR:SLICE s" error[" STR:= if
         i 6 + {: at:n :}
         at begin
            dup s STR:LEN < if
               dup s STR:DATA + c@ [char] ] <>
            else false then
         while 1+ repeat {: end:n :}
         end at - CODE-CAP min {: n:n :}
         s STR:DATA at + CODE n BYTE-COPY
         n CODE-N !
         unloop exit
      then
   loop ;

: COMPILE ( -- )
   SRC-A @ SRC-U @ >str evaluate-closed ;

: CHK ( -- )
   REJECTION:CAPTURE
   ['] COMPILE catch
   REJECTION:BUFFER$ STR:LEN {: rc:n diag-u:n :}
   REJECTION:BUFFER-OFF
   rc 0= if
      true ACCEPTED !  0 CODE-N ! exit
   then
   rc 70 <> diag-u 0= or if
      REJECTION:BUFFER$ type rc throw
   then
   REJECTION:BUFFER$ CODE-FROM-DIAG
   false ACCEPTED ! ;

: ACCEPTS? ( str -- bool ) {: src:str :}
   src STR:LEN SRC-U !  src STR:DATA SRC-A !
   [: CHK ;] TRIAL  ACCEPTED @ ;

: NOTE-TEXT ( -- )
   CHECKER-PROP-GEN:TEXT$ PROP:NOTE ;

: FAIL-AT ( str -- )
   NOTE-TEXT  PROP:FAIL ;

: ASSOC? ( -- bool )
   CHECKER-PROP-GEN:GEN-ASSOC  NOTE-TEXT
   CHECKER-PROP-GEN:TEXT$ ACCEPTS? if true exit then
   s" association rejected" FAIL-AT ;

: SAME-BOOL? ( bool bool -- bool )
   if if true else false then
   else if false else true then then ;

: VERDICT-SAME? ( bool bool -- bool )
   SAME-BOOL? if true exit then
   s" alpha rename changed the verdict" FAIL-AT ;

: CODE-SAME? ( -- bool )
   CODE$ HOLD$ STR:= if true exit then
   s" alpha rename changed the error code" FAIL-AT ;

: ALPHA-ONE? ( -- bool )
   CHECKER-PROP-GEN:TEXT$ ACCEPTS? {: a:bool :}
   HOLD!
   CHECKER-PROP-GEN:RENAME
   CHECKER-PROP-GEN:TEXT$ ACCEPTS? {: b:bool :}
   a b VERDICT-SAME? 0= if false exit then
   a if true exit then
   CODE-SAME? ;

: ALPHA? ( -- bool )
   2 PROP:RND% 0<> if
      CHECKER-PROP-GEN:GEN-VARS
   else
      CHECKER-PROP-GEN:GEN-ILL
   then
   NOTE-TEXT  ALPHA-ONE? ;

: PREPARE ( -- )
   DIR-U @ 0= if
      s" habu-checker-prop" FS:MKTEMP-DIR {: d:str :}
      d STR:DATA DIR d STR:LEN BYTE-COPY
      d STR:LEN DIR-U !
   then
   DIR$ s" case.f" PATH FS:JOIN-PATH PATH-U ! ;

: WRITE-CASE ( -- )
   PREPARE
   PATH$ CHECKER-PROP-GEN:TEXT$ FS:WRITE-ALL ;

: KEEP-ERR ( str n -- ) {: src:str which:n :}
   which 0= if
      src STR:LEN ERR-A-RESERVE
      src STR:DATA 0 ERR-A src STR:LEN BYTE-COPY
      src STR:LEN ERR-A-U !
   else
      src STR:LEN ERR-B-RESERVE
      src STR:DATA 0 ERR-B src STR:LEN BYTE-COPY
      src STR:LEN ERR-B-U !
   then ;

: CHECK-JSON ( CMD:command n -- CMD:command n )
   {: which:n :}
   CMD:RESET
   s" --check" CMD:ARG+
   s" --json" CMD:ARG+
   PATH$ CMD:ARG+
   ENGINE-CANDIDATE:PATH$ TIME:FOREVER CMD:RUN-OUTCOME
   PROCESS:ENDING>RC RC>N {: rc:n :}
   CMD:ERR$ which KEEP-ERR
   rc ;

: WARM-RUN ( CMD:command -- CMD:command )
   0 CHECK-JSON {: rc1:n :}
   1 CHECK-JSON {: rc2:n :}
   rc1 rc2 = ERR-A$ ERR-B$ STR:= and SAME ! ;

: WARM? ( -- bool )
   CHECKER-PROP-GEN:GEN-ANY  NOTE-TEXT  WRITE-CASE
   false SAME !
   [: WARM-RUN ;] CMD:WITH-COMMAND
   SAME @ if true exit then
   s" warm --check --json differed from cold" FAIL-AT ;

: SOUND-WELL? ( -- bool )
   CHECKER-PROP-GEN:GEN-WELL  NOTE-TEXT
   CHECKER-PROP-GEN:TEXT$ ACCEPTS? if true exit then
   s" well-typed program rejected" FAIL-AT ;

: SOUND-ILL? ( -- bool )
   CHECKER-PROP-GEN:GEN-ILL  NOTE-TEXT
   CHECKER-PROP-GEN:TEXT$ ACCEPTS? if
      s" injected defect accepted" FAIL-AT
   then
   CODE$ CHECKER-PROP-GEN:WANT-CODE$ STR:= if
      true exit
   then
   s" injected defect rejected with another code" FAIL-AT ;

: SOUND? ( -- bool )
   2 PROP:RND% 0<> if SOUND-ILL? else SOUND-WELL? then ;

: T-PATH ( str -- ) {: s:str :}
   NAME-N @ s STR:LEN + PATH-CAP > if
      E-STR-CAPACITY throw
   then
   s STR:DATA NAME NAME-N @ + s STR:LEN BYTE-COPY
   s STR:LEN NAME-N +! ;

: DUMP+ ( str -- ) {: s:str :}
   DUMP-N @ s STR:LEN + DUMP-CAP > if
      E-STR-CAPACITY throw
   then
   s STR:DATA DUMP-BUF DUMP-N @ + s STR:LEN BYTE-COPY
   s STR:LEN DUMP-N +! ;

: DUMP$ ( -- str ) DUMP-BUF DUMP-N @ >str ;

: DUMP-ONE ( n -- ) {: at:n :}
   CHECKER-PROP-GEN:GEN-ANY
   0 NAME-N !  0 DUMP-N !
   DIR$ T-PATH  s" /c" T-PATH
   at 100000 + FMT:INT$ {: d:str :}
   d 1 d STR:LEN 1- STR:SLICE T-PATH
   s" .f" T-PATH
   s" \ expect: " DUMP+
   CHECKER-PROP-GEN:WANT-OK? if
      s" accept" DUMP+
   else
      s" reject " DUMP+
      CHECKER-PROP-GEN:WANT-CODE$ DUMP+
   then
   10 >U8 DUMP-BUF DUMP-N @ + c!  1 DUMP-N +!
   CHECKER-PROP-GEN:TEXT$ DUMP+
   NAME$ DUMP$ FS:WRITE-ALL ;

: DUMP ( str n n -- ) {: dir:str count:n seed:n :}
   dir FS:MAKE-DIRS
   dir STR:DATA DIR dir STR:LEN BYTE-COPY
   dir STR:LEN DIR-U !
   seed PROP:SEED!
   count 0 ?do i DUMP-ONE loop
   s" checker-prop: " type count FMT:.INT
   s"  programs" type cr ;

: ARG-N ( n -- n ) {: at:n :}
   at SCRIPT-ARGC >= if
      s" checker-prop: a number must follow the flag"
      EXIT-STATUS:USAGE die
   then
   at SCRIPT-ARGV$ STR:>NUMBER? MATCH option
      none OF
         s" checker-prop: not a number"
         EXIT-STATUS:USAGE die
      ENDOF
      some OF ENDOF
   ;MATCH ;

variable COUNT-ARG
variable SEED-ARG
variable DUMP-AT
variable STRESS?
variable START-NS
variable WARM-N
TYPED-VARIABLE ASSOC-RUN PROP:config
TYPED-VARIABLE ALPHA-RUN PROP:config
TYPED-VARIABLE WARM-CFG PROP:config
TYPED-VARIABLE SOUND-RUN PROP:config

: READ-ARGS ( -- )
   CASES COUNT-ARG !
   PROP:DEFAULT-SEED SEED-ARG !
   -1 DUMP-AT !
   false STRESS? !
   WARM-CASES WARM-N !
   SCRIPT-ARGC 0 ?do
      i SCRIPT-ARGV$ {: a:str :}
      a s" --count" STR:= if
         i 1+ ARG-N COUNT-ARG !
      then
      a s" --seed" STR:= if
         i 1+ ARG-N SEED-ARG !
      then
      a s" --stress" STR:= if
         true STRESS? !
         STRESS-CASES COUNT-ARG !
         WARM-STRESS WARM-N !
      then
      a s" --dump" STR:= if i DUMP-AT ! then
   loop ;

: CONFIGURE ( -- )
   COUNT-ARG @ ASSOC-RUN PROP-CONFIG:COUNT !
   SEED-ARG @ ASSOC-RUN PROP-CONFIG:SEED !
   COUNT-ARG @ ALPHA-RUN PROP-CONFIG:COUNT !
   SEED-ARG @ 1+ ALPHA-RUN PROP-CONFIG:SEED !
   WARM-N @ WARM-CFG PROP-CONFIG:COUNT !
   SEED-ARG @ 2 + WARM-CFG PROP-CONFIG:SEED !
   COUNT-ARG @ SOUND-RUN PROP-CONFIG:COUNT !
   SEED-ARG @ 3 + SOUND-RUN PROP-CONFIG:SEED ! ;

: PROPERTIES ( -- )
   T-RESET  CONFIGURE
   TIME:MONO-NS START-NS !
   s" checker-prop: composition is associative" T-LABEL
   ASSOC-RUN [: ASSOC? ;] PROP:CHECK TTRUE
   s" checker-prop: alpha rename keeps verdict and code"
   T-LABEL
   ALPHA-RUN [: ALPHA? ;] PROP:CHECK TTRUE
   s" checker-prop: warm --check --json equals cold" T-LABEL
   WARM-CFG [: WARM? ;] PROP:CHECK TTRUE
   s" checker-prop: well-typed accepted, defect rejected"
   T-LABEL
   SOUND-RUN [: SOUND? ;] PROP:CHECK TTRUE
   s" checker-prop: " type COUNT-ARG @ FMT:.INT
   s"  cases, seed " type SEED-ARG @ FMT:.INT
   s" , " type START-NS @ TIME:ELAPSED-MS FMT:.INT
   s"  ms" type cr
   T-LABEL-CLEAR  T-REPORT ;

public

: MAIN ( -- )
   READ-ARGS
   DUMP-AT @ 0< if PROPERTIES exit then
   DUMP-AT @ 1+ SCRIPT-ARGV$
   DUMP-AT @ 2 + ARG-N
   DUMP-AT @ 3 + ARG-N DUMP ;

;package

CHECKER-PROP-TEST:MAIN
