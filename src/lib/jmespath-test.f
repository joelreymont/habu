\ jmespath-test.f - JMESPATH:COMPILE and JMESPATH:SEARCH over the JMESPath
\ compliance tests, vendored from jmespath.py's tests/compliance
\ (https://github.com/jmespath/jmespath.py, MIT, its LICENSE beside them) in
\ test/fixtures/jmespath/. Each case is compiled and searched over its
\ given value: a result case passes when the result's text is JSON:VALUE=
\ to the expected one, an error case when COMPILE or SEARCH throws its
\ kind's code, COMPILE alone for a syntax error, an unknown function and an
\ invalid arity, and a case with neither, a parse benchmark, when COMPILE
\ takes it; every other case fails, an error of a kind JMESPath does not
\ name too. Each failure prints its file, expression, given value, expected
\ and actual result; each file prints its passed count, and its count of
\ cases and the total are asserted, so a fixture that loses cases fails.
\ The pinned cases after them hold what the compliance tests do not.
\ Then four large inputs run within a ceiling: a merge, a long call, a
\ large multi-select hash and a run of expression references.
\ Then sum, avg, ceil and floor answer exact text, and SEARCH's budget
\ passes what fits it and refuses what does not.
\ Run: bin/hb --load src/lib/jmespath-test.f

require src/lib/error.f
require src/core/exit-status.f
require src/lib/string.f
require src/lib/string-option.f
require src/lib/fmt.f
require src/lib/fs.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/arena.f
require src/lib/reason.f
require src/lib/adt/option.f
require src/lib/json/value.f
require src/lib/json/equal.f
require src/lib/time.f
require src/lib/test/assert.f
require src/lib/jmespath.f
require src/lib/jmespath/node.f
require src/lib/jmespath/compile.f
require src/lib/jmespath/search.f

package JMESPATH-TEST

variable PASSED
variable CASES
variable TOTAL

\ The bytes a search may ask its scratch for: a case's need is far below
\ it.
268435456 constant BUDGET

\ The compiled expression between COMPILE and SEARCH; the reason text the
\ last throw stated; the search's result.
TYPED-VARIABLE COMPILED JMESPATH:expr
TYPED-VARIABLE WHY ^VEC:vector<u8>
TYPED-VARIABLE OUT ^VEC:vector<u8>

: NEW-TEXT ( -- ^VEC:vector<u8> ) HEAP:ALLOCATOR VEC:NEW-BYTES ;

\ The code of an error kind, none for a kind JMESPath does not name.
: KIND-CODE ( JSON:value -- option<n> ) {: k :}
   k s" syntax" JSON:STRING= if JMESPATH:E-SYNTAX OPTION:SOME exit then
   k s" invalid-type" JSON:STRING= if
      JMESPATH:E-INVALID-TYPE OPTION:SOME exit
   then
   k s" invalid-value" JSON:STRING= if
      JMESPATH:E-INVALID-VALUE OPTION:SOME exit
   then
   k s" invalid-arity" JSON:STRING= if
      JMESPATH:E-INVALID-ARITY OPTION:SOME exit
   then
   k s" unknown-function" JSON:STRING= if
      JMESPATH:E-UNKNOWN-FUNCTION OPTION:SOME exit
   then
   OPTION:NONE ;

\ The kinds the CONTRACT has COMPILE throw, so that compiling an
\ expression is enough to reject it.
: COMPILE-CODE? ( n -- bool ) {: code:n :}
   code JMESPATH:E-SYNTAX =  code JMESPATH:E-UNKNOWN-FUNCTION =  or
   code JMESPATH:E-INVALID-ARITY = or ;

: KEEP-WHY ( n -- ) {: code:n :}
   WHY @ 0 VEC:RESIZE
   code REASON:TEXT$ WHY @ VEC:APPEND ;

\ Compiles the text into the arena and searches the given value within n
\ bytes: 0 when both returned, else the code the first throw answered;
\ true when COMPILE threw it.
: ATTEMPT ( str JSON:value n ^ARENA:arena -- n bool )
   {: t:str given most:n a:^ :}
   OUT @ 0 VEC:RESIZE
   [: t a JMESPATH:COMPILE COMPILED ! ;] catch {: c1:n :}
   c1 0<> if c1 KEEP-WHY c1 true exit then
   [: COMPILED @ given most OUT @ JMESPATH:SEARCH ;] catch {: c2:n :}
   c2 0<> if c2 KEEP-WHY then
   c2 false ;

: SHOW ( str str -- ) {: label:str s:str :}
   s"   " type label type s" : " type s type cr ;

: SHOW-ACTUAL ( n bool -- ) {: code:n compiled:bool :}
   code 0= if s" actual" OUT @ VEC:BYTES SHOW exit then
   s"   actual: error " type code ERROR:NAME$ type
   compiled if s"  from COMPILE" else s"  from SEARCH" then type
   s" : " type WHY @ VEC:BYTES type cr ;

\ Prints the failed case and counts it failed.
: FAILED ( str str JSON:value JSON:value n bool -- )
   {: file:str t:str given want code:n compiled:bool :}
   s" FAIL " type file type s" : " type t type cr
   s" given" given JSON:TEXT$ SHOW
   s" expected" want JSON:TEXT$ SHOW
   code compiled SHOW-ACTUAL
   file T-LABEL false TTRUE ;

: PASS ( -- ) 1 PASSED +! true TTRUE ;

\ Whether the code is the kind's, thrown by COMPILE for a kind
\ COMPILE-CODE? holds.
: THREW? ( JSON:value n bool -- bool ) {: kind code:n compiled:bool :}
   kind KIND-CODE MATCH option
      none OF false ENDOF
      some OF {: want:n :}
         code want =  want COMPILE-CODE? 0= compiled or  and
      ENDOF
   ;MATCH ;

\ The case's verdict, given what ATTEMPT answered.
: VERDICT ( JSON:value n bool -- bool ) {: c code:n compiled:bool :}
   c s" error" JSON:FIND MATCH option
      some OF code compiled THREW? ENDOF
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
   t given BUDGET [: ATTEMPT ;] ARENA:WITH {: code:n compiled:bool :}
   c code compiled VERDICT if PASS exit then
   file t given c WANT code compiled FAILED ;

: RUN-CASE ( JSON:value str JSON:value -- ) {: c file:str given :}
   1 CASES +!
   c s" expression" JSON:GET [: file given c JUDGE ;] JSON:WITH-STRING ;

: RUN-GROUP ( JSON:value str -- ) {: g file:str :}
   g s" given" JSON:GET {: given :}
   g s" cases" JSON:GET [: file given RUN-CASE ;] JSON:EACH ;

: REPORT ( str -- ) {: file:str :}
   file type s" : " type PASSED @ FMT:.INT s"  passed" type cr ;

\ Runs the file's cases, of which it holds count.
: RUN-FILE ( str n -- ) {: name:str count:n :}
   0 PASSED !  0 CASES !
   NEW-TEXT {: path:^ :}
   s" test/fixtures/jmespath/" path VEC:APPEND  name path VEC:APPEND
   NEW-TEXT {: text:^ :}
   path VEC:BYTES text FS:READ-FILE+ 0= if
      path VEC:BYTES EXIT-STATUS:FAILURE die
   then
   text VEC:BYTES JSON:PARSE [: name RUN-GROUP ;] JSON:EACH
   name REPORT
   name T-LABEL  CASES @ count T=
   CASES @ TOTAL +!
   text VEC:DELETE  path VEC:DELETE ;

\ ---- pinned cases ---------------------------------------------------------

\ The case c, a JSON text with a result or an error, of the expression
\ over the given JSON text, judged as a compliance case is.
: PIN ( str str str -- ) {: t:str given:str c:str :}
   t s" pinned" given JSON:PARSE c JSON:PARSE JUDGE ;

: OVER-NULL ( str str -- ) {: t:str c:str :}
   t s\" {\"foo\": null}" c PIN ;

\ A sub-expression is search(right, search(left, doc)): its right side
\ runs on a null left side too.
: PIN-SUB ( -- )
   s" foo.type(@)" s\" {\"result\": \"null\"}" OVER-NULL
   s" missing.type(@)" s\" {\"result\": \"null\"}" OVER-NULL
   s" missing.to_string(@)" s\" {\"result\": \"null\"}" OVER-NULL
   s" missing.not_null(@, 'x')" s\" {\"result\": \"x\"}" OVER-NULL
   s" missing.length(@)" s\" {\"error\": \"invalid-type\"}" OVER-NULL ;

\ Two numbers whose exponent no cell holds have no value to compare.
: PIN-HUGE ( -- )
   s" `1e99999999999999999999` == `1e99999999999999999999`"
   s" null" s\" {\"error\": \"invalid-value\"}" PIN
   s" contains(`[1e99999999999999999999]`, `1e99999999999999999999`)"
   s" null" s\" {\"error\": \"invalid-value\"}" PIN ;

\ A syntax error's text: the byte offset, what belongs there, what is.
: PIN-REASON ( -- )
   s" foo.]" s" null" JSON:PARSE BUDGET [: ATTEMPT ;] ARENA:WITH
   {: code:n compiled:bool :}
   s" pinned: foo.]" T-LABEL
   code JMESPATH:E-SYNTAX T=  compiled TTRUE
   WHY @ VEC:BYTES
   s" at 4: expected a name, *, [ or { after ., found `]`" T$= ;

\ The expression over the given JSON text throws the code: 0 when it
\ returns.
: PIN-OVER ( str str n -- ) {: t:str given:str want:n :}
   t given JSON:PARSE BUDGET [: ATTEMPT ;] ARENA:WITH drop
   t T-LABEL  want T= ;

\ The expression over null throws the code.
: PIN-CODE ( str n -- ) {: t:str want:n :} t s" null" want PIN-OVER ;

\ The expression over null throws the code, its reason starting with the
\ text: the place of the operation that failed.
: PIN-PLACE ( str n str -- ) {: t:str want:n head:str :}
   t want PIN-CODE
   WHY @ VEC:BYTES head STR:STARTS-WITH? TTRUE ;

\ A run-time number past the range a comparison or a call takes, rejected
\ at the comparison's operator or the call's name.
: PIN-RANGE ( -- )
   s" `1e99999999999999999999` == `1`" JMESPATH:E-INVALID-VALUE
   s" at 25: " PIN-PLACE
   s" `1e99999999999999999999` < `1`" JMESPATH:E-INVALID-VALUE
   s" at 25: " PIN-PLACE
   s" foo | sum(`[1e99999999999999999999]`)" JMESPATH:E-INVALID-VALUE
   s" at 6: " PIN-PLACE ;

\ A key a multi-select hash repeats keeps its first place and takes its
\ last pair's value, and the pairs that value replaces still run. The
\ bytes are compared: JSON:VALUE= does not see member order. Over null
\ a hash is null and runs no pair, so these run over {}.
: PIN-HASH ( -- )
   s" {b: `0`, a: `1`, b: `2`, c: `3`, a: `4`}" s" {}" 0 PIN-OVER
   OUT @ VEC:BYTES s\" {\"b\":2,\"a\":4,\"c\":3}" T$=
   s" {a: length(`1`), a: `2`}" s" {}" JMESPATH:E-INVALID-TYPE
   PIN-OVER ;

\ The text JSON:PARSE states for the text, which is no JSON value, kept
\ in v.
: READER-WHY ( str ^VEC:vector<u8> -- ) {: t:str v:^ :}
   [: t JSON:PARSE ;] catch {: x code:n :}
   code REASON:TEXT$ v VEC:APPEND ;

\ The reader's text for {a:1} is the one pinned here.
: PIN-READER ( ^VEC:vector<u8> -- ) {: inner:^ :}
   NEW-TEXT {: want:^ :}
   s" 1:2: expected a member name or `}`, found `a`; " want VEC:APPEND
   s" write the member's name in double quotes, " want VEC:APPEND
   s" or close the object with `}`" want VEC:APPEND
   inner VEC:BYTES want VEC:BYTES T$=
   want VEC:DELETE ;

\ The last reason is the literal's rejection, then the reader's text.
: PIN-WITHIN ( ^VEC:vector<u8> -- ) {: inner:^ :}
   NEW-TEXT {: want:^ :}
   s" at 0: expected a JSON value in backticks, found ``{a:1}``"
   want VEC:APPEND
   s" ; within it, " want VEC:APPEND  inner VEC:BYTES want VEC:APPEND
   WHY @ VEC:BYTES want VEC:BYTES T$=
   want VEC:DELETE ;

\ A literal that is no JSON value: the token's rejection, then the JSON
\ reader's own text about the literal's bytes.
: PIN-LITERAL ( -- )
   NEW-TEXT {: inner:^ :}
   s" {a:1}" inner READER-WHY
   s" `{a:1}`" JMESPATH:E-SYNTAX PIN-CODE
   inner PIN-READER  inner PIN-WITHIN
   inner VEC:DELETE ;

300000 constant DEEP

\ DEEP negations of @: COMPILE and SEARCH each keep a stack of their own,
\ so neither recurses as deep as the expression nests.
: PIN-DEEP ( -- )
   NEW-TEXT {: v:^ :}
   DEEP 0 ?do s" !" v VEC:APPEND loop
   s" @" v VEC:APPEND
   v VEC:BYTES s" true" s\" {\"result\": true}" PIN
   v VEC:DELETE ;

: RUN-PINNED ( -- )
   0 PASSED !
   PIN-SUB PIN-HUGE PIN-REASON PIN-LITERAL PIN-RANGE PIN-HASH
   PIN-DEEP
   s" pinned" REPORT ;

\ ---- large inputs ---------------------------------------------------------

\ A linear search of each input takes well under a second, a quadratic one
\ minutes: the ceiling tells them apart and is no measure.
5000 constant CEILING-MS

: INT+ ( n ^VEC:vector<u8> -- ) {: k:n out:^ :} k FMT:INT$ out VEC:APPEND ;

\ Appends sep unless the text ends in the { that opens an object.
: SEP+ ( str ^VEC:vector<u8> -- ) {: sep:str out:^ :}
   out out VEC:COUNT 1- VEC:AT c@ [char] { = if exit then
   sep out VEC:APPEND ;

\ Member "k<k>":<val>.
: MEMBER+ ( n n ^VEC:vector<u8> -- ) {: k:n val:n out:^ :}
   s" ," out SEP+
   s\" \"k" out VEC:APPEND  k out INT+
   s\" \":" out VEC:APPEND  val out INT+ ;

\ Members "k<i>":<i + v> for i in [lo, hi).
: MEMBERS+ ( n n n ^VEC:vector<u8> -- ) {: lo:n hi:n v:n out:^ :}
   hi lo ?do i  i v +  out MEMBER+ loop ;

\ Members "k<i>":<i + v> for i from hi - 1 down to lo.
: REVERSED+ ( n n n ^VEC:vector<u8> -- ) {: lo:n hi:n v:n out:^ :}
   hi lo - 0 ?do  hi 1- i -  dup v +  out MEMBER+ loop ;

: OBJECT+ ( n n n ^VEC:vector<u8> -- ) {: lo:n hi:n v:n out:^ :}
   s" {" out VEC:APPEND  lo hi v out MEMBERS+  s" }" out VEC:APPEND ;

\ Compiles and searches as JUDGE does: the code, then the milliseconds.
: TIMED ( str JSON:value -- n n ) {: t:str given :}
   TIME:MONO-NS {: t0:n :}
   t given BUDGET [: ATTEMPT ;] ARENA:WITH drop
   t0 TIME:ELAPSED-MS ;

\ The search answers the text want within the ceiling.
: FAST ( str str JSON:value str -- ) {: label:str t:str given want:str :}
   label T-LABEL
   t given TIMED {: code:n ms:n :}
   code 0 T=
   ms CEILING-MS < TTRUE
   OUT @ VEC:BYTES want STR:= TTRUE ;

\ Two objects of 20,000 members, 10,000 shared, which b holds in reverse
\ order: each key stands where it first appears, with b's value where b
\ has it.
: LARGE-MERGE ( -- )
   NEW-TEXT {: given:^ :}
   s\" {\"a\":" given VEC:APPEND  0 20000 0 given OBJECT+
   s\" ,\"b\":{" given VEC:APPEND
   10000 20000 100000 given REVERSED+
   20000 30000 100000 given MEMBERS+
   s" }}" given VEC:APPEND
   NEW-TEXT {: want:^ :}
   s" {" want VEC:APPEND  0 10000 0 want MEMBERS+
   10000 30000 100000 want MEMBERS+  s" }" want VEC:APPEND
   s" merge of 20,000 members" s" merge(a, b)"
   given VEC:BYTES JSON:PARSE  want VEC:BYTES FAST
   given VEC:DELETE  want VEC:DELETE ;

\ not_null of 99,999 nulls and then b.
: LARGE-CALL ( -- )
   NEW-TEXT {: t:^ :}
   s" not_null(" t VEC:APPEND
   99999 0 ?do s" a, " t VEC:APPEND loop
   s" b)" t VEC:APPEND
   s" not_null of 100,000 arguments" t VEC:BYTES
   s\" {\"b\":1}" JSON:PARSE s" 1" FAST
   t VEC:DELETE ;

\ The key of LARGE-HASH's pair i: k0 to k39999, then k39999 down to k0.
: HASH-KEY ( n -- n ) {: i:n :}
   i 40000 < if i exit then
   79999 i - ;

\ Keys k0 to k39999, then each again in reverse order, the values 0 to
\ 79999: each key keeps its first place with its later pair's value.
: LARGE-HASH ( -- )
   NEW-TEXT {: t:^ :}
   s" {" t VEC:APPEND
   80000 0 ?do
      s" , " t SEP+
      s" k" t VEC:APPEND  i HASH-KEY t INT+
      s" : `" t VEC:APPEND  i t INT+  s" `" t VEC:APPEND
   loop
   s" }" t VEC:APPEND
   NEW-TEXT {: want:^ :}
   s" {" want VEC:APPEND
   40000 0 ?do i  79999 i -  want MEMBER+ loop
   s" }" want VEC:APPEND
   s" hash of 80,000 pairs" t VEC:BYTES
   s" {}" JSON:PARSE  want VEC:BYTES FAST
   t VEC:DELETE  want VEC:DELETE ;

\ 1,000,000 expression references, which not_null does not take; a call
\ nested per reference runs the machine stack past its bounds.
: LARGE-REFERENCES ( -- )
   NEW-TEXT {: t:^ :}
   s" not_null(&a" t VEC:APPEND
   999999 0 ?do s" , &a" t VEC:APPEND loop
   s" )" t VEC:APPEND
   s" not_null of 1,000,000 expression references" T-LABEL
   t VEC:BYTES s" {}" JSON:PARSE TIMED {: code:n ms:n :}
   code JMESPATH:E-INVALID-TYPE T=
   ms CEILING-MS < TTRUE
   t VEC:DELETE ;

: LARGE ( -- ) LARGE-MERGE LARGE-CALL LARGE-HASH LARGE-REFERENCES ;

\ ---- exact numbers and the budget -----------------------------------------

\ The expression over the JSON text within n bytes: 0 when it returned,
\ its result in OUT, else the code it threw.
: TRY ( str str n -- n ) {: t:str doc:str most:n :}
   t doc JSON:PARSE most [: ATTEMPT ;] ARENA:WITH drop ;

\ The expression over the JSON text within n bytes answers the last text,
\ byte for byte.
: GIVES ( str str n str -- ) {: t:str doc:str most:n want:str :}
   t T-LABEL
   t doc most TRY 0 T=
   OUT @ VEC:BYTES want T$= ;

\ The expression over the JSON text throws E-LIMIT within n bytes, its
\ reason naming n.
: REFUSED ( str str n -- ) {: t:str doc:str most:n :}
   t T-LABEL
   t doc most TRY JMESPATH:E-LIMIT T=
   NEW-TEXT {: want:^ :}
   s" at most " want VEC:APPEND  most FMT:INT$ want VEC:APPEND
   s"  bytes" want VEC:APPEND
   WHY @ VEC:BYTES want VEC:BYTES STR:FIND-SUB MATCH option
      some OF drop true ENDOF
      none OF false ENDOF
   ;MATCH TTRUE
   want VEC:DELETE ;

\ k mod 1000, a point and k mod 100 in two digits.
: AMOUNT+ ( n ^VEC:vector<u8> -- ) {: k:n out:^ :}
   k 1000 mod FMT:INT$ out VEC:APPEND
   s" ." out VEC:APPEND
   k 100 mod 10 < if s" 0" out VEC:APPEND then
   k 100 mod FMT:INT$ out VEC:APPEND ;

\ The amounts AMOUNT+ writes for 0 to 109999, which sum to 110 times
\ 499500 plus 1100 times 49.50: 54999450.00.
: AMOUNTS ( -- ^VEC:vector<u8> )
   NEW-TEXT {: out:^ :}
   s" [" out VEC:APPEND
   110000 0 ?do
      i 0<> if s" ," out VEC:APPEND then
      i out AMOUNT+
   loop
   s" ]" out VEC:APPEND
   out ;

\ @ in k lists: [[…[@]…]].
: NESTED ( n -- ^VEC:vector<u8> ) {: k:n :}
   NEW-TEXT {: out:^ :}
   k 0 ?do s" [" out VEC:APPEND loop
   s" @" out VEC:APPEND
   k 0 ?do s" ]" out VEC:APPEND loop
   out ;

\ @ piped through k lists of it twice, each doubling the text.
: DOUBLED ( n -- ^VEC:vector<u8> ) {: k:n :}
   NEW-TEXT {: out:^ :}
   s" @" out VEC:APPEND
   k 0 ?do s"  | [@,@]" out VEC:APPEND loop
   out ;

\ b's three empty strings joined by s, then k - 1 times by the text before,
\ each join doubling it: join(…join(s, b)…, b).
: JOINS ( n -- ^VEC:vector<u8> ) {: k:n :}
   NEW-TEXT {: out:^ :}
   k 0 ?do s" join(" out VEC:APPEND loop
   s" s" out VEC:APPEND
   k 0 ?do s" , b)" out VEC:APPEND loop
   out ;

\ A quote as s, three empty strings as b.
: QUOTE-DOC ( -- str ) s\" {\"s\":\"\\\"\",\"b\":[\"\",\"\",\"\"]}" ;

: EXACT ( -- )
   s" sum(@)" s" [0.1, 0.2]" BUDGET s" 0.3" GIVES
   s" sum(@)" s" [0.1,0.2,0.3]" BUDGET s" 0.6" GIVES
   s" avg(@)" s" [0.1,0.2]" BUDGET s" 0.15" GIVES
   s" avg(@)" s" [1,2]" BUDGET s" 1.5" GIVES
   AMOUNTS {: doc:^ :}
   s" sum(@)" doc VEC:BYTES BUDGET s" 54999450.00" GIVES
   doc VEC:DELETE ;

: ROUNDING ( -- )
   s" [ceil(@), floor(@)]" s" 1.5" BUDGET s" [2,1]" GIVES
   s" [ceil(@), floor(@)]" s" -1.5" BUDGET s" [-1,-2]" GIVES
   s" [ceil(@), floor(@)]" s" 0.99999999999999999999" BUDGET
   s" [1,0]" GIVES
   s" [ceil(@), floor(@)]" s" 1e3" BUDGET s" [1000,1000]" GIVES ;

: BUDGETED ( -- )
   40 DOUBLED {: twice:^ :}
   twice VEC:BYTES s\" {\"a\":1}" 4096 REFUSED
   twice VEC:DELETE
   AMOUNTS {: doc:^ :}
   20 NESTED {: deep:^ :}
   deep VEC:BYTES doc VEC:BYTES 8388608 REFUSED
   deep VEC:DELETE  doc VEC:DELETE
   s" people[*].name" s\" {\"people\":[{\"name\":\"a\"},{\"name\":\"b\"}]}"
   BUDGET s\" [\"a\",\"b\"]" GIVES
   3 JOINS {: few:^ :}
   few VEC:BYTES QUOTE-DOC BUDGET
   s\" \"\\\"\\\"\\\"\\\"\\\"\\\"\\\"\\\"\"" GIVES
   few VEC:DELETE
   24 JOINS {: many:^ :}
   many VEC:BYTES QUOTE-DOC 1048576 REFUSED
   many VEC:DELETE ;

: RUN ( -- )
   T-RESET
   NEW-TEXT WHY !  NEW-TEXT OUT !  0 TOTAL !
   s" basic.json" 18 RUN-FILE
   s" benchmarks.json" 16 RUN-FILE
   s" boolean.json" 60 RUN-FILE
   s" current.json" 3 RUN-FILE
   s" escape.json" 8 RUN-FILE
   s" filters.json" 88 RUN-FILE
   s" functions.json" 175 RUN-FILE
   s" identifiers.json" 125 RUN-FILE
   s" indices.json" 59 RUN-FILE
   s" literal.json" 41 RUN-FILE
   s" multiselect.json" 53 RUN-FILE
   s" pipe.json" 17 RUN-FILE
   s" slice.json" 41 RUN-FILE
   s" syntax.json" 135 RUN-FILE
   s" unicode.json" 4 RUN-FILE
   s" wildcard.json" 65 RUN-FILE
   s" every file" T-LABEL  TOTAL @ 908 T=
   s" all: " type TOTAL @ FMT:.INT s"  cases" type cr
   RUN-PINNED
   LARGE
   EXACT  ROUNDING  BUDGETED
   WHY @ VEC:DELETE  OUT @ VEC:DELETE
   T-REPORT ;

RUN

;package
