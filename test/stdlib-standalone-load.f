\ Every flat src/lib/<name>.f module bare-loads (`bin/hb --load` in a fresh
\ child, empty stdin, exit 0): it requires its own dependency closure. The load
\ checks two requires E-UNREQUIRED does not judge: a call in text a word
\ evaluates, which is no file's, and an `[if]` whose flag asks whether a name
\ is loaded, whose arm a resident load order can choose.
\ Each module loads as the walk of src/lib finds it, with no list or exclusion
\ table; nested src/lib/<sub>/ and *-test.f files are out of scope, covered by
\ their own suites. A module whose own ?TARGET excludes this host ends in that
\ E-TARGET rejection, status 70, naming the module's file.

require src/lib/error.f
require src/lib/string.f
require src/lib/memory.f
require src/lib/fs.f
require src/lib/process.f
require src/lib/process-argv.f
require src/lib/test/assert.f
require src/lib/test/ending.f
require src/lib/engine-candidate.f
require src/lib/time.f

package STDLIB-STANDALONE-LOAD

2048 constant CAP
40 constant MODULE-FLOOR                     \ min flat modules; guards a broken walk
47 constant SLASH

create OUT CAP allot
create ERR CAP allot
create EMPTY 1 allot
variable MODULES-N
TYPED-VARIABLE JSON-SEEN bool

: TRUE ( -- bool ) 0 0= ;
: FALSE ( -- bool ) 0 0= 0= ;

: SLASHES ( str -- n ) {: s:str :}
   0 0 begin dup s STR:LEN < while
      dup s STR:DATA + c@ SLASH = if swap 1+ swap then
      1+
   repeat drop ;

: SUFFIX? ( str str -- bool ) {: s:str ss:str :}
   s STR:LEN ss STR:LEN < if FALSE exit then
   s STR:DATA s STR:LEN ss STR:LEN - +  ss STR:LEN >str  ss  STR:= ;

\ A flat module is src/lib/<name>.f and not a -test.f: two '/' bytes; a nested
\ src/lib/<sub>/<name>.f has three.
: FLAT-MODULE? ( str -- bool ) {: s:str :}
   s s" .f" SUFFIX? 0= if FALSE exit then
   s s" -test.f" SUFFIX? if FALSE exit then
   s SLASHES 2 = ;

: ELSEWHERE? ( str str -- bool ) {: p:str err:str :}
   err s" error[E-TARGET]" STR:STARTS-WITH? 0= if FALSE exit then
   err p STR:COUNT-SUB 0 > ;

: LOADS ( str -- )
   {: p:str :}
   PROC-ARGV-RESET
   s" --load" PROC-ARGV+
   p PROC-ARGV+
   ENGINE-CANDIDATE:PATH$  EMPTY 0 >str  OUT CAP >LEN
   ERR CAP >LEN  TIME:FOREVER RUN-ARGV-STDIN-CAPTURE-OUTCOME
   {: outu:len erru:len oc :}
   ERR erru LEN>N >str {: err:str :}
   p T-LABEL
   p OUT outu LEN>N >str err oc  p err ELSEWHERE? if 70 else 0 then
   T-ENDING-EXITED= ;

: COLLECT ( str -- ) {: s:str :}     \ FS:WALK-FILES callback
   s FLAT-MODULE? 0= if exit then
   MODULES-N @ 1+ MODULES-N !
   s s" src/lib/json.f" STR:= if TRUE JSON-SEEN ! then
   s LOADS ;

public

: RUN ( -- )
   T-RESET
   0 MODULES-N !  FALSE JSON-SEEN !
   s" src/lib" [: COLLECT ;] FS:WALK-FILES
   s" flat lib modules discovered" T-LABEL  MODULES-N @ MODULE-FLOOR >= TTRUE
   s" src/lib/json.f discovered" T-LABEL   JSON-SEEN @ TTRUE
   T-REPORT
   s" stdlib-standalone-load-test: ok" type cr ;

;package

STDLIB-STANDALONE-LOAD:RUN
