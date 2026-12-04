\ jmespath-test.f - JMESPATH:COMPILE and JMESPATH:SEARCH over the JMESPath
\ compliance tests, vendored from jmespath.py's tests/compliance
\ (https://github.com/jmespath/jmespath.py, MIT, its LICENSE beside them) in
\ test/fixtures/jmespath/. Each case is compiled and searched over its
\ given value: a result case passes when the result's text is JSON:VALUE=
\ to the expected one, an error case when COMPILE or SEARCH throws its
\ kind's code, and a case with neither, a parse benchmark, when COMPILE
\ takes it. A case COMPILE refuses with E-UNKNOWN-FUNCTION calls a function,
\ which this package does not implement: it is skipped and counted. Each
\ failure prints its file, expression, given value, expected and actual
\ result; each file prints its passed and skipped counts.
\ Run: bin/hb --load src/lib/jmespath-test.f

require src/lib/error.f
require src/core/exit-status.f
require src/lib/string.f
require src/lib/fmt.f
require src/lib/fs.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/arena.f
require src/lib/reason.f
require src/lib/adt/option.f
require src/lib/json/value.f
require src/lib/json/equal.f
require src/lib/test/assert.f
require src/lib/jmespath.f
require src/lib/jmespath/node.f
require src/lib/jmespath/compile.f
require src/lib/jmespath/search.f

package JMESPATH-TEST

variable PASSED
variable SKIPPED

\ The compiled expression between COMPILE and SEARCH; the reason text the
\ last throw stated; the search's result.
TYPED-VARIABLE COMPILED JMESPATH:expr
TYPED-VARIABLE WHY ^VEC:vector<u8>
TYPED-VARIABLE OUT ^VEC:vector<u8>

: NEW-TEXT ( -- ^VEC:vector<u8> ) HEAP:ALLOCATOR VEC:NEW-BYTES ;

: KIND-CODE ( JSON:value -- n ) {: k :}
   k s" syntax" JSON:STRING= if JMESPATH:E-SYNTAX exit then
   k s" invalid-type" JSON:STRING= if JMESPATH:E-INVALID-TYPE exit then
   k s" invalid-value" JSON:STRING= if JMESPATH:E-INVALID-VALUE exit then
   k s" invalid-arity" JSON:STRING= if JMESPATH:E-INVALID-ARITY exit then
   k s" unknown-function" JSON:STRING= if
      JMESPATH:E-UNKNOWN-FUNCTION exit
   then
   0 ;

: KEEP-WHY ( n -- ) {: code:n :}
   WHY @ 0 VEC:RESIZE
   code REASON:TEXT$ WHY @ VEC:APPEND ;

\ Compiles the text into the arena and searches the given value: 0 when
\ both returned, else the code the first throw answered.
: ATTEMPT ( str JSON:value ^ARENA:arena -- n ) {: t:str given a:^ :}
   OUT @ 0 VEC:RESIZE
   [: t a JMESPATH:COMPILE COMPILED ! ;] catch {: c1:n :}
   c1 0<> if c1 KEEP-WHY c1 exit then
   [: COMPILED @ given OUT @ JMESPATH:SEARCH ;] catch {: c2:n :}
   c2 0<> if c2 KEEP-WHY then
   c2 ;

: SHOW ( str str -- ) {: label:str s:str :}
   s"   " type label type s" : " type s type cr ;

: SHOW-ACTUAL ( n -- ) {: code:n :}
   code 0= if s" actual" OUT @ VEC:BYTES SHOW exit then
   s"   actual: error " type code ERROR:NAME$ type
   s" : " type WHY @ VEC:BYTES type cr ;

\ Prints the failed case and counts it failed.
: FAILED ( str str JSON:value JSON:value n -- )
   {: file:str t:str given want code:n :}
   s" FAIL " type file type s" : " type t type cr
   s" given" given JSON:TEXT$ SHOW
   s" expected" want JSON:TEXT$ SHOW
   code SHOW-ACTUAL
   file T-LABEL false TTRUE ;

: PASS ( -- ) 1 PASSED +! true TTRUE ;

\ The case's verdict, given the code ATTEMPT answered.
: VERDICT ( JSON:value n -- bool ) {: c code:n :}
   c s" error" JSON:FIND MATCH option
      some OF KIND-CODE code = ENDOF
      none OF
         c s" result" JSON:FIND MATCH option
            some OF
               code 0= if
                  JSON:TEXT$ OUT @ VEC:BYTES JSON:VALUE=
               else drop false then
            ENDOF
            none OF code 0= ENDOF
         ;MATCH
      ENDOF
   ;MATCH ;

\ The expected part: the result or error, or `compiles` for a benchmark.
: WANT ( JSON:value -- JSON:value ) {: c :}
   c s" error" JSON:FIND MATCH option
      some OF ENDOF
      none OF
         c s" result" JSON:FIND MATCH option
            some OF ENDOF
            none OF s\" \"compiles\"" JSON:PARSE ENDOF
         ;MATCH
      ENDOF
   ;MATCH ;

: JUDGE ( str str JSON:value JSON:value -- ) {: t:str file:str given c :}
   t given [: ATTEMPT ;] ARENA:WITH {: code:n :}
   code JMESPATH:E-UNKNOWN-FUNCTION = if 1 SKIPPED +! exit then
   c code VERDICT if PASS exit then
   file t given c WANT code FAILED ;

: RUN-CASE ( JSON:value str JSON:value -- ) {: c file:str given :}
   c s" expression" JSON:GET [: file given c JUDGE ;] JSON:WITH-STRING ;

: RUN-GROUP ( JSON:value str -- ) {: g file:str :}
   g s" given" JSON:GET {: given :}
   g s" cases" JSON:GET [: file given RUN-CASE ;] JSON:EACH ;

: REPORT ( str -- ) {: file:str :}
   file type s" : " type PASSED @ FMT:.INT s"  passed, " type
   SKIPPED @ FMT:.INT s"  skipped" type cr ;

: RUN-FILE ( str -- ) {: name:str :}
   0 PASSED !  0 SKIPPED !
   NEW-TEXT {: path:^ :}
   s" test/fixtures/jmespath/" path VEC:APPEND  name path VEC:APPEND
   NEW-TEXT {: text:^ :}
   path VEC:BYTES text FS:READ-FILE+ 0= if
      path VEC:BYTES EXIT-STATUS:FAILURE die
   then
   text VEC:BYTES JSON:PARSE [: name RUN-GROUP ;] JSON:EACH
   name REPORT
   text VEC:DELETE  path VEC:DELETE ;

: RUN ( -- )
   T-RESET
   NEW-TEXT WHY !  NEW-TEXT OUT !
   s" basic.json" RUN-FILE
   s" benchmarks.json" RUN-FILE
   s" boolean.json" RUN-FILE
   s" current.json" RUN-FILE
   s" escape.json" RUN-FILE
   s" filters.json" RUN-FILE
   s" functions.json" RUN-FILE
   s" identifiers.json" RUN-FILE
   s" indices.json" RUN-FILE
   s" literal.json" RUN-FILE
   s" multiselect.json" RUN-FILE
   s" pipe.json" RUN-FILE
   s" slice.json" RUN-FILE
   s" syntax.json" RUN-FILE
   s" unicode.json" RUN-FILE
   s" wildcard.json" RUN-FILE
   WHY @ VEC:DELETE  OUT @ VEC:DELETE
   T-REPORT ;

RUN

;package
