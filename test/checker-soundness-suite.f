\ checker-soundness-suite.f - a certified body must not exceed its declared effect.

require src/lib/adt/option.f
require src/lib/test/assert.f
require src/lib/test/subject.f
require src/lib/test/ending.f
require src/lib/process.f
require src/lib/time.f
require src/lib/string.f
require test/checker-soundness-words.f

package CHECKER-SOUNDNESS

\ Text body as a subject that loads the cases' words first.
: SRC$ ( str -- str ) {: body:str :}
   SB-RESET  s\" require test/checker-soundness-words.f\n" SB-APPEND  body SB-APPEND  SB$ ;

public

\ Source src, run as the subject, exits with code want.
: RUNS ( str n -- ) {: src:str want:n :}
   src TIME:FOREVER SUBJECT:RUN {: out:str err:str oc :}
   src out err oc want T-ENDING-EXITED= ;


\ CHECK-QUIET-CANDIDATE!: -1 certified, 0 rejected, 1 uncheckable.
: QUOTATION-INPUTS ( -- )
   s" a quotation consuming a narrower input does not satisfy a wider parameter" T-LABEL
   s" CS-Q1 ( -- ) [: CHECKER-SOUNDNESS:TAKE-U8 ;] CHECKER-SOUNDNESS:CALL-I64"
      CHECK-QUIET-CANDIDATE! 0 T=
   s" a quotation consuming a wider input satisfies a narrower parameter" T-LABEL
   s" CS-Q2 ( -- ) [: CHECKER-SOUNDNESS:TAKE-I64 ;] CHECKER-SOUNDNESS:CALL-U8"
      CHECK-QUIET-CANDIDATE! -1 T=
   s" an exact quotation input still passes" T-LABEL
   s" CS-Q3 ( -- ) [: CHECKER-SOUNDNESS:TAKE-I64 ;] CHECKER-SOUNDNESS:CALL-I64"
      CHECK-QUIET-CANDIDATE! -1 T=
   s" a nested quotation input reverses the direction twice" T-LABEL
   s" CS-Q6 ( -- ) [: CHECKER-SOUNDNESS:CALL-U8 ;] CHECKER-SOUNDNESS:CALL-I64-Q"
      CHECK-QUIET-CANDIDATE! -1 T=
   s" CS-Q7 ( -- ) [: CHECKER-SOUNDNESS:CALL-I64 ;] CHECKER-SOUNDNESS:CALL-U8-Q"
      CHECK-QUIET-CANDIDATE! 0 T=
   s" an install with is takes a wider input and a narrower output, as a call does" T-LABEL
   s" CS-Q8 ( -- ) ['] CHECKER-SOUNDNESS:TAKE-I64 is CHECKER-SOUNDNESS:SET-U8"
      CHECK-QUIET-CANDIDATE! -1 T=
   s" CS-Q9 ( -- ) ['] CHECKER-SOUNDNESS:TAKE-U8 is CHECKER-SOUNDNESS:SET-I64"
      CHECK-QUIET-CANDIDATE! 0 T=
   s" CS-Q10 ( -- ) ['] CHECKER-SOUNDNESS:MK-U8 is CHECKER-SOUNDNESS:GET-I64"
      CHECK-QUIET-CANDIDATE! -1 T=
   s" CS-Q11 ( -- ) ['] CHECKER-SOUNDNESS:MK-I64 is CHECKER-SOUNDNESS:GET-U8"
      CHECK-QUIET-CANDIDATE! 0 T=
   s" the accepted shapes execute" T-LABEL
   [: TAKE-I64 ;] CALL-U8
   [: CALL-U8 ;] CALL-I64-Q
   ['] TAKE-I64 is SET-U8  MK-U8 SET-U8
   ['] MK-U8 is GET-I64  GET-I64 3 T=
   depth 0 T= ;


: CALLABLE-TAILS ( -- )
   s" a quotation whose output keeps its input stack is not such a callable" T-LABEL
   s" CS-K4 ( -- n ) [: 1 ;] CHECKER-SOUNDNESS:TAIL-TWICE" CHECK-QUIET-CANDIDATE! 0 T=
   s" CS-K6 ( x -- x n n ) [: 1 ;] CHECKER-SOUNDNESS:TAIL-ONCE" CHECK-QUIET-CANDIDATE! 0 T=
   s" CS-K7 ( -- n ) [: ;] CHECKER-SOUNDNESS:TAIL-ONCE" CHECK-QUIET-CANDIDATE! 0 T=
   s" a declared callable passes on, and a callee naming the input row takes the quotation" T-LABEL
   s" CS-K8 ( R [ -- S ] -- S ) CHECKER-SOUNDNESS:TAIL-ONCE" CHECK-QUIET-CANDIDATE! -1 T=
   s" CS-K9 ( -- n ) [: 1 ;] CHECKER-SOUNDNESS:TAIL-NAMED" CHECK-QUIET-CANDIDATE! -1 T=
   [: 1 ;] TAIL-NAMED 1 T=
   s" the rejection shows the callable's output keeping its input row" T-LABEL
   s" : CS-K10 ( -- n ) [: 1 ;] CHECKER-SOUNDNESS:TAIL-ONCE ;" SRC$ 70
   s" error[E-MISMATCH]: callable row escape" SUBJECT:REJECTED? TTRUE
   s" : CS-K10 ( -- n ) [: 1 ;] CHECKER-SOUNDNESS:TAIL-ONCE ;" SRC$ 70
   s\" = found: [ C -- C n ]\n" SUBJECT:REJECTED? TTRUE
   s" : CS-K11 ( -- n ) [: ;] CHECKER-SOUNDNESS:TAIL-ONCE ;" SRC$ 70
   s\" = found: [ C -- C ]\n" SUBJECT:REJECTED? TTRUE
   s" a callable left under its own copy names the row that would contain itself" T-LABEL
   s" : CS-K98 ( R [ R -- R ] -- R ) dup execute ;" 70 SUBJECT:REJECTED {: e:str ok:bool :}
   ok TTRUE
   e s" error[E-MISMATCH]: `execute` would make a stack row contain itself" STR:CONTAINS? TTRUE
   \ the rendering indents each note by the width of the line number's gutter
   e s\" = expected: R\n" STR:CONTAINS? TTRUE
   e s\" = found: R [ R -- R ]\n" STR:CONTAINS? TTRUE
   s" a named word's input names the row that would contain itself" T-LABEL
   s" : CS-TAKE ( R [ R -- R ] -- R ) execute ; : CS-K105 ( R [ R -- R ] -- R ) dup CS-TAKE ;" 70
   s" error[E-MISMATCH]: `CS-TAKE` would make a stack row contain itself"
      SUBJECT:REJECTED? TTRUE
   s" a recursive call's input names the row that would contain itself" T-LABEL
   s" : CS-K106 ( R [ R -- R ] bool -- R ) IF dup true RECURSE EXIT THEN execute ;" 70
   s" error[E-MISMATCH]: `RECURSE` would make a stack row contain itself"
      SUBJECT:REJECTED? TTRUE
   s" a callable copy left at the body's end is a value left over" T-LABEL
   s" : CS-K99 ( R [ R -- R ] -- R ) dup >r execute r> ;" 70
   s" error[E-MISMATCH]: CS-K99 ends with [ -- ] on the stack; its signature promises nothing"
      SUBJECT:REJECTED? TTRUE
   s" a callable copy met at an exit's join, not a call's input, keeps the mismatch text" T-LABEL
   s" : W ( S -- S [ S -- S ] ) [: ;] ; : XE ( R bool -- R [ R -- R ] ) IF W EXIT THEN W W nip ;" 70
   s" error[E-MISMATCH]: `;` takes [ R [ R -- R ] -- R [ R -- R ] ]; the stack holds [ R -- R ]"
      SUBJECT:REJECTED? TTRUE
   s" a callable argument that leaves a callable on its own row keeps the mismatch text" T-LABEL
   s" : W ( S -- S [ S -- S ] ) [: ;] ; : CS-T ( [ A -- A ] -- ) drop ;  : CS-K103 ( -- ) [: W ;] CS-T ;" 70
   s" error[E-MISMATCH]: `CS-T` takes [ -- ]; the stack holds [ A -- A [ A -- A ] ]"
      SUBJECT:REJECTED? TTRUE
   s" a call missing the argument its callable takes keeps the mismatch text" T-LABEL
   s" : W ( S -- S [ S -- S ] ) [: ;] ; : CS-K104 ( R [ R [ R -- R ] -- R ] -- R ) execute ;" 70
   s" error[E-MISMATCH]: `execute` takes [ -- ]; the stack holds nothing"
      SUBJECT:REJECTED? TTRUE
   s" a callable copy on the return row it runs on is a return-stack rejection" T-LABEL
   s" : CS-K100 ( R [ R -- R | U -- U ] -- R ) dup >r execute r> drop ;" 70
   s" error[E-RETURN-STACK]" SUBJECT:REJECTED? TTRUE
   s" the rejection reads the same whatever the definition holds beneath it" T-LABEL
   s" : CS-K19 ( x -- x n n ) [: 1 ;] CHECKER-SOUNDNESS:TAIL-ONCE ;" SRC$ 70
   s" error[E-MISMATCH]: callable row escape" SUBJECT:REJECTED? TTRUE
   s" : CS-K19 ( x -- x n n ) [: 1 ;] CHECKER-SOUNDNESS:TAIL-ONCE ;" SRC$ 70
   s\" = found: [ C -- C n ]\n" SUBJECT:REJECTED? TTRUE
   s" its inferred effect is the body's up to the rejection, not the declared one" T-LABEL
   s" true REJECTION:JSON! : CS-K22 ( x -- x n n ) [: 1 ;] CHECKER-SOUNDNESS:TAIL-ONCE ;" SRC$ 70
   s\" \"code\":\"E-MISMATCH\"" SUBJECT:REJECTED? TTRUE
   s" true REJECTION:JSON! : CS-K22 ( x -- x n n ) [: 1 ;] CHECKER-SOUNDNESS:TAIL-ONCE ;" SRC$ 70
   s\" \"inferred\":\"x -- x [ -- n ]\"" SUBJECT:REJECTED? TTRUE
   s" a capture past the render buffers' first sizes grows them and leaves later renders without row tails" T-LABEL
   CAPTURE-PAST$ CHECK-QUIET-CANDIDATE! 0 T=
   \ The subject grows its own buffers, then renders with them.
   s" CHECKER-SOUNDNESS:CAPTURE-PAST$ CHECK-QUIET-CANDIDATE! drop : CS-K91 ( -- ) [: CHECKER-SOUNDNESS:TAKE-U8 ;] CHECKER-SOUNDNESS:CALL-I64 ;" SRC$ 70
   s\" error[E-MISMATCH]: `CHECKER-SOUNDNESS:CALL-I64` takes [ i64 -- ]; the stack holds [ u8 -- ]\n"
      SUBJECT:REJECTED? TTRUE
   s" a forwarder may not pass the word's own input row as the callable's" T-LABEL
   s" CS-K12 ( R [ R -- B ] -- B ) CHECKER-SOUNDNESS:TAIL-TWICE" CHECK-QUIET-CANDIDATE! 0 T=
   s" CS-K13 ( [ A -- B ] -- B ) CHECKER-SOUNDNESS:TAIL-ONCE" CHECK-QUIET-CANDIDATE! 0 T=
   s" CS-K14 ( R [ A -- B ] -- B ) CHECKER-SOUNDNESS:TAIL-ONCE" CHECK-QUIET-CANDIDATE! 0 T=
   \ The named row met from the callable's output side instead of its input.
   s" CS-K16 ( R [ R n -- R ] -- R ) CHECKER-SOUNDNESS:TAIL-ARG" CHECK-QUIET-CANDIDATE! 0 T=
   s" CS-K17 ( R [ R -- R ] -- R ) CHECKER-SOUNDNESS:TAIL-KEEP" CHECK-QUIET-CANDIDATE! 0 T=
   \ A row-preserving callable is no `[ -- S ]` either: a callee
   \ `( R [ -- S ] -- S ) >r 1 r> execute` runs it on `R n`, so S = R is unsound.
   s" CS-K15 ( R [ -- ] -- R ) CHECKER-SOUNDNESS:TAIL-ONCE" CHECK-QUIET-CANDIDATE! 0 T=
   s" the rejection shows the word's own row standing in for the callable's" T-LABEL
   s" : CS-K26 ( R [ R -- B ] -- B ) CHECKER-SOUNDNESS:TAIL-ONCE ;" SRC$ 70
   s" error[E-MISMATCH]: callable row escape" SUBJECT:REJECTED? TTRUE
   s" : CS-K26 ( R [ R -- B ] -- B ) CHECKER-SOUNDNESS:TAIL-ONCE ;" SRC$ 70
   s\" = held: A would escape into R\n" SUBJECT:REJECTED? TTRUE
   s" : CS-K26 ( R [ R -- B ] -- B ) CHECKER-SOUNDNESS:TAIL-ONCE ;" SRC$ 70
   s\" = found: [ R -- B ]\n" SUBJECT:REJECTED? TTRUE
   s" : CS-K27 ( R [ A -- A ] -- R ) CHECKER-SOUNDNESS:TAIL-KEEP ;" SRC$ 70
   s\" = held: B would escape into A\n" SUBJECT:REJECTED? TTRUE
   s" : CS-K27 ( R [ A -- A ] -- R ) CHECKER-SOUNDNESS:TAIL-KEEP ;" SRC$ 70
   s\" = found: [ A -- A ]\n" SUBJECT:REJECTED? TTRUE
   s" true REJECTION:JSON! : CS-K28 ( R [ R -- B ] -- B ) CHECKER-SOUNDNESS:TAIL-ONCE ;" SRC$ 70
   s\" \"help\":\"declare the callable `[ R -- S ]` from the word's input row" SUBJECT:REJECTED? TTRUE
   s" true REJECTION:JSON! : CS-K72 ( R [ R -- B ] -- B ) CHECKER-SOUNDNESS:TAIL-ONCE ;" SRC$ 70
   s\" ; held row A would escape into R\"" SUBJECT:REJECTED? TTRUE
   s" and the declarations it names certify" T-LABEL
   s" CS-K29 ( R [ -- ] -- R ) CHECKER-SOUNDNESS:TAIL-KEEP" CHECK-QUIET-CANDIDATE! -1 T=
   s" a callable's output callable is held the same way" T-LABEL
   s" CS-K23 ( R [ R -- R [ A -- B ] ] -- B ) CHECKER-SOUNDNESS:TAIL-NEST" CHECK-QUIET-CANDIDATE! 0 T=
   \ A nested literal that keeps its stack is held at depth 2.
   s" CS-K24 ( x -- x n n ) [: [: 1 ;] ;] CHECKER-SOUNDNESS:TAIL-NEST" CHECK-QUIET-CANDIDATE! 0 T=
   s" CS-K25 ( R [ R -- R [ -- B ] ] -- B ) CHECKER-SOUNDNESS:TAIL-NEST" CHECK-QUIET-CANDIDATE! -1 T=
   s" and so is a callable's input callable" T-LABEL
   s" CS-K30 ( R [ R -- R ] -- R ) [: CHECKER-SOUNDNESS:TAIL-UNDER ;] swap CHECKER-SOUNDNESS:TAIL-APPLY"
      CHECK-QUIET-CANDIDATE! 0 T=
   s" a declared callable passes on to a callee naming the input row" T-LABEL
   s" CS-K18 ( R [ -- S ] -- S ) CHECKER-SOUNDNESS:TAIL-NAMED" CHECK-QUIET-CANDIDATE! -1 T=
   s" a literal running a captured callable keeps the callable's row" T-LABEL
   s" : CS-K120 ( R [ R -- R ] -- R ) {: f :} 1 [: f execute ;] execute drop ;" 70
   s" error[E-MISMATCH]: `execute` takes nothing; the stack holds n" SUBJECT:REJECTED? TTRUE
   s" : CS-K121 ( R [ R -- R ] -- R ) {: f :} 1 [: f execute ;] drop f execute drop ;" 70
   s" error[E-MISMATCH]: `execute` takes nothing; the stack holds n" SUBJECT:REJECTED? TTRUE
   s" : CS-K123 ( R [ R -- R ] -- R ) {: f :} 1 [: f CHECKER-SOUNDNESS:TAIL-NAMED ;] execute drop ;" SRC$ 70
   s" error[E-MISMATCH]: `execute` takes nothing; the stack holds n" SUBJECT:REJECTED? TTRUE
   s" : CS-K124 ( R [ R -- R ] bool -- R ) {: f b :} 1 [: b IF f execute ELSE f execute THEN ;] execute drop ;" 70
   s" error[E-MISMATCH]: `execute` takes nothing; the stack holds n" SUBJECT:REJECTED? TTRUE
   s" a literal's run renames its tail inside its cells too" T-LABEL
   s" : CS-EXEC ( R [ R -- R ] -- R [ R -- R ] ) dup >r execute r> ; : CS-K125 ( R [ R -- R ] -- R ) 5 swap [: CS-EXEC ;] execute drop drop ;" 70
   s" error[E-MISMATCH]: `execute` takes [ R -- R ]; the stack holds n [ R -- R ]" SUBJECT:REJECTED? TTRUE
   s" : CS-EXEC ( R [ R -- R ] -- R [ R -- R ] ) dup >r execute r> ; : CS-K125 ( R [ R -- R ] -- R ) 5 swap [: CS-EXEC ;] execute drop drop ;" 70
   s\" = expected: [ R -- R ]\n" SUBJECT:REJECTED? TTRUE
   s" : CS-EXEC ( R [ R -- R ] -- R [ R -- R ] ) dup >r execute r> ; : CS-K125 ( R [ R -- R ] -- R ) 5 swap [: CS-EXEC ;] execute drop drop ;" 70
   s\" = help: give `execute` [ R -- R ]: convert or replace the value before it\n"
      SUBJECT:REJECTED? TTRUE
   s" and the copy of a literal's tail stays extensible to the caller's window" T-LABEL
   s" CS-K126 ( R [ R -- S ] -- S ) [: CHECKER-SOUNDNESS:TAIL-NAMED ;] execute" CHECK-QUIET-CANDIDATE! -1 T=
   s" and a stale tail a binding made a push is renamed with the push's tail" T-LABEL
   s" : CS-EXEC ( R [ R -- R ] -- R [ R -- R ] ) dup >r execute r> ; : CS-K132 ( R [ R n -- R n ] -- R ) [: 5 swap [: [: CS-EXEC ;] catch drop drop ;] execute ;] execute ;" 70
   s" error[E-MISMATCH]: CS-K132 ends with stale<R n> on the stack" SUBJECT:REJECTED? TTRUE
   s" a literal's call keeps the linear value its open row was bound to" T-LABEL
   s" CS-K127 ( CHECKER-SOUNDNESS:ltok -- CHECKER-SOUNDNESS:ltok ) [: ['] CHECKER-SOUNDNESS:LTOK-KEEP CHECKER-SOUNDNESS:TAIL-NAMED ;] CHECKER-SOUNDNESS:TAIL-NAMED"
      CHECK-QUIET-CANDIDATE! -1 T=
   s" CS-K128 ( CHECKER-SOUNDNESS:ltok -- CHECKER-SOUNDNESS:ltok ) [: ['] CHECKER-SOUNDNESS:LTOK-KEEP ['] CHECKER-SOUNDNESS:TAIL-NAMED execute ;] CHECKER-SOUNDNESS:TAIL-NAMED"
      CHECK-QUIET-CANDIDATE! -1 T=
   s" and one that copies it is rejected" T-LABEL
   s" : CS-K129 ( CHECKER-SOUNDNESS:ltok -- CHECKER-SOUNDNESS:ltok CHECKER-SOUNDNESS:ltok ) [: ['] CHECKER-SOUNDNESS:LTOK-KEEP CHECKER-SOUNDNESS:TAIL-DUPAPPLY ;] CHECKER-SOUNDNESS:TAIL-NAMED ;" SRC$ 70
   s" error[E-LINEAR-COPY]: a value copied while its type was open turned out linear" SUBJECT:REJECTED? TTRUE
   s" : CS-K130 ( CHECKER-SOUNDNESS:ltok -- CHECKER-SOUNDNESS:ltok CHECKER-SOUNDNESS:ltok ) [: ['] CHECKER-SOUNDNESS:LTOK-KEEP CHECKER-SOUNDNESS:TAIL-APPLY2 ;] CHECKER-SOUNDNESS:TAIL-NAMED ;" SRC$ 70
   s" error[E-LINEAR-COPY]: a value copied while its type was open turned out linear" SUBJECT:REJECTED? TTRUE
   s" : CS-K129-D ( CHECKER-SOUNDNESS:ltok -- CHECKER-SOUNDNESS:ltok CHECKER-SOUNDNESS:ltok ) [: ['] CHECKER-SOUNDNESS:LTOK-KEEP CHECKER-SOUNDNESS:TAIL-DUPAPPLY-D ;] CHECKER-SOUNDNESS:TAIL-NAMED ;" SRC$ 70
   s" error[E-LINEAR-COPY]: a linear value is copied here" SUBJECT:REJECTED? TTRUE
   s" : CS-K130-D ( CHECKER-SOUNDNESS:ltok -- CHECKER-SOUNDNESS:ltok CHECKER-SOUNDNESS:ltok ) [: ['] CHECKER-SOUNDNESS:LTOK-KEEP CHECKER-SOUNDNESS:TAIL-APPLY2-D ;] CHECKER-SOUNDNESS:TAIL-NAMED ;" SRC$ 70
   s" error[E-LINEAR-COPY]: a linear value is copied here" SUBJECT:REJECTED? TTRUE
   s" and one that drops it is rejected" T-LABEL
   s" : CS-K131 ( CHECKER-SOUNDNESS:ltok -- ) [: ['] CHECKER-SOUNDNESS:LTOK-END CHECKER-SOUNDNESS:TAIL-NAMED ;] execute ;" SRC$ 70
   s" error[E-LINEAR-DROP]: a linear value is discarded here" SUBJECT:REJECTED? TTRUE
   s" a literal's callable demanded by a caller's input is held rigid" T-LABEL
   s" CS-K94 ( -- ) 5 [: drop 7 ;] false CHECKER-SOUNDNESS:TAIL-T6 ." CHECK-QUIET-CANDIDATE! 0 T=
   s" CS-K95 ( -- ) 5 [: drop 7 ;] false [: IF drop [: ;] THEN [: ;] swap execute execute ;] execute ." CHECK-QUIET-CANDIDATE! 0 T=
   s" a literal's cleanup demanded by a caller's input is held rigid" T-LABEL
   s" CS-K113 ( -- ) [: swap ;] false CHECKER-SOUNDNESS:TAIL-F6" CHECK-QUIET-CANDIDATE! 0 T=
   s" CS-K114 ( -- ) [: swap ;] false [: IF drop [: ;] THEN [: ;] swap finally ;] execute" CHECK-QUIET-CANDIDATE! 0 T=
   s" CS-K96 ( -- ) 5 [: drop 7 ;] CHECKER-SOUNDNESS:TAIL-T13 ." CHECK-QUIET-CANDIDATE! 0 T=
   s" a back edge tying one tail of a run quotation to another rejects" T-LABEL
   s" : CS-K115 ( n -- ) [: CHECKER-SOUNDNESS:TAIL-NAMED ;] swap 0 ?do [: 1 ;] over execute drop drop [: CHECKER-SOUNDNESS:TAIL-RERUN ;] loop drop ;" SRC$ 70
   s" = found: [ C [ C -- C ] -- C ]" SUBJECT:REJECTED? TTRUE
   s" a callable run through a quotation leaves nothing, so `.` after it underflows" T-LABEL
   s" : CS-RUN ( R [ R -- S ] -- S ) execute ; : CS-K107 ( -- ) [: ;] [: CS-RUN ;] execute . ; CS-K107" 70
   s" error[E-INPUT-UNDERFLOW]" SUBJECT:REJECTED? TTRUE
   s" a quotation kept in a local runs callables of two effects, each on its own" T-LABEL
   s" : CS-RUN ( R [ R -- S ] -- S ) execute ; : CS-K109 ( -- ) [: CS-RUN ;] {: k :} 1 2 [: + ;] k execute . 5 [: 1 + ;] k execute . ; CS-K109"
      0 RUNS
   SUBJECT:OUT$ s\" 3\n6\n" T$=
   s" a literal handed to a word naming its input row is copied, not bound in place" T-LABEL
   s" : CS-RUN2 ( R [ R -- S ] -- S ) execute ; : CS-K110 ( -- ) [: ;] dup CS-RUN2 drop ; CS-K110" 0
      SUBJECT:EXITED? TTRUE
   s" a word's fixed [ -- ] does not meet a declared [ n -- n ] slot" T-LABEL
   s" : CS-KQ ( -- [ -- ] ) [: ;] ; : CS-QW1 ( [ n -- n ] -- ) drop ; : CS-K111 ( -- ) CS-KQ CS-QW1 ; CS-K111" 70
   s" error[E-MISMATCH]: `CS-QW1` takes [ n -- n ]; the stack holds [ -- ]" SUBJECT:REJECTED? TTRUE ;


: CALLABLE-HOLDS ( -- )
   s" CS-K30's callable inside a literal, run or returned, is held the same way" T-LABEL
   s" CS-K31 ( R [ R -- R ] -- R ) [: [: CHECKER-SOUNDNESS:TAIL-UNDER ;] swap CHECKER-SOUNDNESS:TAIL-APPLY ;] execute"
      CHECK-QUIET-CANDIDATE! 0 T=
   s" CS-K32 ( R -- R [ R [ R -- R ] -- R ] ) [: [: CHECKER-SOUNDNESS:TAIL-UNDER ;] swap CHECKER-SOUNDNESS:TAIL-APPLY ;]"
      CHECK-QUIET-CANDIDATE! 0 T=
   s" a join or a generic word does not let a literal take a declared callable's row" T-LABEL
   s" CS-K33 ( R [ R [ R -- R ] -- R ] [ R -- R ] f -- R ) swap >r IF drop [: CHECKER-SOUNDNESS:TAIL-UNDER ;] THEN r> CHECKER-SOUNDNESS:TAIL-APPLY"
      CHECK-QUIET-CANDIDATE! 0 T=
   s" CS-K34 ( R [ R [ R -- R ] -- R ] [ R -- R ] f -- R ) swap >r IF drop [: CHECKER-SOUNDNESS:TAIL-UNDER ;] ELSE THEN r> CHECKER-SOUNDNESS:TAIL-APPLY"
      CHECK-QUIET-CANDIDATE! 0 T=
   s" CS-K35 ( R [ R [ R -- R ] -- R ] [ R -- R ] -- R ) >r [: CHECKER-SOUNDNESS:TAIL-UNDER ;] CHECKER-SOUNDNESS:TAIL-PICK1 r> CHECKER-SOUNDNESS:TAIL-APPLY"
      CHECK-QUIET-CANDIDATE! 0 T=
   s" CS-K36 ( R [ R [ R -- R ] -- R ] [ R -- R ] -- R ) >r [: CHECKER-SOUNDNESS:TAIL-UNDER ;] swap CHECKER-SOUNDNESS:TAIL-PICK2 r> CHECKER-SOUNDNESS:TAIL-APPLY"
      CHECK-QUIET-CANDIDATE! 0 T=
   s" CS-K92 ( R [ R [ R -- R ] -- R ] -- R ) [: CHECKER-SOUNDNESS:TAIL-UNDER ;] [: CHECKER-SOUNDNESS:TAIL-EQ2 ;] CHECKER-SOUNDNESS:TAIL-K"
      CHECK-QUIET-CANDIDATE! 0 T=
   s" CS-K93 ( R [ R [ R -- R ] -- R ] -- R ) [: CHECKER-SOUNDNESS:TAIL-UNDER ;] swap [: CHECKER-SOUNDNESS:TAIL-EQ2 ;] CHECKER-SOUNDNESS:TAIL-K"
      CHECK-QUIET-CANDIDATE! 0 T=
   s" the rejection names the side whose row escaped, whichever branch holds it" T-LABEL
   s" : CS-K71 ( R [ R [ R -- R ] -- R ] [ R -- R ] f -- R ) swap >r IF drop [: CHECKER-SOUNDNESS:TAIL-UNDER ;] ELSE THEN r> CHECKER-SOUNDNESS:TAIL-APPLY ;" SRC$ 70
   s\" = held: A would escape into R\n" SUBJECT:REJECTED? TTRUE
   s" : CS-K71 ( R [ R [ R -- R ] -- R ] [ R -- R ] f -- R ) swap >r IF drop [: CHECKER-SOUNDNESS:TAIL-UNDER ;] ELSE THEN r> CHECKER-SOUNDNESS:TAIL-APPLY ;" SRC$ 70
   s\" = found: [ R -- R ]\n" SUBJECT:REJECTED? TTRUE
   \ Joins of two values: neither may narrow the other's declared row.
   s" CS-K44 ( R [ -- S ] -- S ) [: 1 ;] swap CHECKER-SOUNDNESS:TAIL-PICK2 execute" CHECK-QUIET-CANDIDATE! 0 T=
   s" CS-K45 ( R [ -- S ] -- S ) [: 1 ;] CHECKER-SOUNDNESS:TAIL-PICK2 execute" CHECK-QUIET-CANDIDATE! 0 T=
   s" CS-K47 ( R [ -- S ] f -- S ) IF drop [: 1 ;] THEN execute" CHECK-QUIET-CANDIDATE! 0 T=
   s" a family argument demands its declared callable" T-LABEL
   s" CS-K49 ( R ^CHECKER-SOUNDNESS:tailvals<[ -- R ]> -- R ) @ CHECKER-SOUNDNESS:TAIL-VK" CHECK-QUIET-CANDIDATE! 0 T=
   s" a type variable may not take a held tail inside a family argument" T-LABEL
   s" CS-K88 ( R -- R ) [: [: ;] CHECKER-SOUNDNESS:TAIL-HF ;] CHECKER-SOUNDNESS:TAIL-TV drop" CHECK-QUIET-CANDIDATE! 0 T=
   s" CS-K89 ( R -- R ) [: [: ;] CHECKER-SOUNDNESS:TAIL-HG ;] CHECKER-SOUNDNESS:TAIL-TV drop" CHECK-QUIET-CANDIDATE! 0 T=
   s" a family argument stays demanded through a retag" T-LABEL
   s" CS-K75 ( R ^CHECKER-SOUNDNESS:tailvals<[ -- R ]> ^[ -- R ] -- R ) swap @ swap @ CHECKER-SOUNDNESS:TAIL-RETAG CHECKER-SOUNDNESS:TAIL-VK" CHECK-QUIET-CANDIDATE! 0 T=
   s" a pointee stays demanded through a retag" T-LABEL
   s" CS-K76 ( R ^[ -- R ] -- R ) dup @ CHECKER-SOUNDNESS:TAIL-RETAGP CHECKER-SOUNDNESS:TAIL-STORE" CHECK-QUIET-CANDIDATE! 0 T=
   s" a nested family argument stays demanded through a retag" T-LABEL
   s" CS-K77 ( R ^CHECKER-SOUNDNESS:tailvals<CHECKER-SOUNDNESS:tailvals<[ -- R ]>> ^[ -- R ] -- R ) swap @ swap @ CHECKER-SOUNDNESS:TAIL-RETAGN CHECKER-SOUNDNESS:TAIL-VKN" CHECK-QUIET-CANDIDATE! 0 T=
   s" a view's element type stays demanded inside a record" T-LABEL
   s" CS-K78 ( R CHECKER-SOUNDNESS:tailview<p,q,a,[ -- ]> -- R CHECKER-SOUNDNESS:tailview<p,q,a,[ R -- R ]> ) CHECKER-SOUNDNESS:TAIL-TAKEV" CHECK-QUIET-CANDIDATE! 0 T=
   s" a literal stored beside a cell takes the cell's row" T-LABEL
   s" CS-K79 ( -- ) CHECKER-SOUNDNESS:TAIL-QI [: 1 + ;] CHECKER-SOUNDNESS:TAIL-ST" CHECK-QUIET-CANDIDATE! -1 T=
   s" CS-K80 ( -- ) CHECKER-SOUNDNESS:TAIL-Q0 [: ;] CHECKER-SOUNDNESS:TAIL-ST" CHECK-QUIET-CANDIDATE! -1 T=
   s" a literal pinned to the caller's row is not the cell's row" T-LABEL
   s" CS-K81 ( R -- R ) [: ;] CHECKER-SOUNDNESS:TAIL-PIN CHECKER-SOUNDNESS:TAIL-Q0 swap CHECKER-SOUNDNESS:TAIL-ST" CHECK-QUIET-CANDIDATE! 0 T=
   s" a provided callable is instantiated on a copy, never retyping its cell" T-LABEL
   s" CS-K82 ( R [ R -- R ] -- R ) {: q :} CHECKER-SOUNDNESS:TAIL-Q0 [: ;] 2dup CHECKER-SOUNDNESS:TAIL-ST {: p l :} l CHECKER-SOUNDNESS:TAIL-PIN drop q p !"
      CHECK-QUIET-CANDIDATE! 0 T=
   s" CS-K83 ( R [ R -- R ] -- R ) {: q :} CHECKER-SOUNDNESS:TAIL-Q0 dup @ {: p l :} l CHECKER-SOUNDNESS:TAIL-PIN drop q p !"
      CHECK-QUIET-CANDIDATE! 0 T=
   s" CS-K84 ( R [ R -- R ] -- R ) {: q :} CHECKER-SOUNDNESS:TAIL-Q0 [: ;] 2dup swap ! {: p l :} l CHECKER-SOUNDNESS:TAIL-PIN drop q p !"
      CHECK-QUIET-CANDIDATE! 0 T=
   s" a declared callable pinned to the caller's row still runs on an empty stack" T-LABEL
   s" CS-K87 ( R [ -- ] -- R ) {: q :} q CHECKER-SOUNDNESS:TAIL-PIN drop q CHECKER-SOUNDNESS:TAIL-TAKE0"
      CHECK-QUIET-CANDIDATE! -1 T=
   s" a family built around a literal takes the declared callable's row" T-LABEL
   s" CS-K74 ( -- ) [: 1 + ;] CHECKER--SOUNDNESS-TAILHOOK:MAKE CHECKER-SOUNDNESS:TAIL-QH !" CHECK-QUIET-CANDIDATE! -1 T=
   s" a does> clause forwarding its row is rejected" T-LABEL
   s" : CS-K37 ( -- ) create does> ( R [ R -- S ] -- S ) drop CHECKER-SOUNDNESS:TAIL-G ;" SRC$ 70
   s" callable row escape" SUBJECT:REJECTED? TTRUE
   s" : CS-K38 ( -- ) create does> ( R [ A -- B ] -- B ) drop CHECKER-SOUNDNESS:TAIL-G ;" SRC$ 70
   s" callable row escape" SUBJECT:REJECTED? TTRUE
   s" a store or an install demands the declared callable" T-LABEL
   s" CS-K39 ( ^[ R [ R -- S ] -- S ] -- ) ['] CHECKER-SOUNDNESS:TAIL-G swap !" CHECK-QUIET-CANDIDATE! 0 T=
   s" CS-K48 ( -- ) ['] CHECKER-SOUNDNESS:TAIL-UNDER is CHECKER-SOUNDNESS:TAIL-QR" CHECK-QUIET-CANDIDATE! 0 T=
   s" : CS-K48 ( -- ) ['] CHECKER-SOUNDNESS:TAIL-UNDER is CHECKER-SOUNDNESS:TAIL-QR ;" SRC$ 70
   s" callable row escape" SUBJECT:REJECTED? TTRUE
   s" CS-K41 ( -- ) ['] CHECKER-SOUNDNESS:TAIL-G is CHECKER-SOUNDNESS:TAIL-DF" CHECK-QUIET-CANDIDATE! 0 T=
   s" an install with is names the escape" T-LABEL
   s" : CS-K40 ( -- ) [: CHECKER-SOUNDNESS:TAIL-G ;] is CHECKER-SOUNDNESS:TAIL-DF ;" SRC$ 70
   s" error[E-MISMATCH]: callable row escape: a callable declared with an implicit input row cannot keep or name the stack it runs on; held row A would escape into C" SUBJECT:REJECTED? TTRUE
   s" : CS-K40 ( -- ) [: CHECKER-SOUNDNESS:TAIL-G ;] is CHECKER-SOUNDNESS:TAIL-DF ;" SRC$ 70
   s\" = found: [ C -- D ]\n" SUBJECT:REJECTED? TTRUE
   s" true REJECTION:JSON! : CS-K73 ( -- ) [: CHECKER-SOUNDNESS:TAIL-G ;] is CHECKER-SOUNDNESS:TAIL-DF ;" SRC$ 70
   s\" \"code\":\"E-MISMATCH\",\"message\":\"callable row escape: a callable declared with an implicit input row cannot keep or name the stack it runs on; held row A would escape into C\"" SUBJECT:REJECTED? TTRUE
   s" true REJECTION:JSON! : CS-K73 ( -- ) [: CHECKER-SOUNDNESS:TAIL-G ;] is CHECKER-SOUNDNESS:TAIL-DF ;" SRC$ 70
   s\" \"token\":\"is\"" SUBJECT:REJECTED? TTRUE
   s" true REJECTION:JSON! : CS-K73 ( -- ) [: CHECKER-SOUNDNESS:TAIL-G ;] is CHECKER-SOUNDNESS:TAIL-DF ;" SRC$ 70
   s\" \"inferred\":\"-- [ E [ A -- F ] -- F ]\"" SUBJECT:REJECTED? TTRUE
   s" CS-K42 ( ^[ -- S ] -- ) [: ;] swap !" CHECK-QUIET-CANDIDATE! 0 T=
   s" CS-K43 ( R [ R -- S ] ^[ -- S ] -- R ) !" CHECK-QUIET-CANDIDATE! 0 T=
   s" a cell over a callable whose tails differ is rejected at its declaration" T-LABEL
   s" TYPED-VARIABLE CS-QB [ -- S ]" 70
   s" error[E-BAD-STORAGE]: the type of `CS-QB` may hold a linear value" SUBJECT:REJECTED? TTRUE
   s" TYPED-VARIABLE CS-QB [ -- S ]" 70
   s" = evaluated: TYPED-VARIABLE CS-QB [ -- S ]" SUBJECT:REJECTED? TTRUE
   s" TYPED-VARIABLE CS-QD [ [ -- S ] -- S ]" 70
   s" error[E-BAD-STORAGE]: the type of `CS-QD` may hold a linear value" SUBJECT:REJECTED? TTRUE
   s" TYPED-VARIABLE CS-QD [ [ -- S ] -- S ]" 70
   s" = evaluated: TYPED-VARIABLE CS-QD [ [ -- S ] -- S ]" SUBJECT:REJECTED? TTRUE
   s" TYPED-VARIABLE CS-QN [ R [ R -- S ] -- S ]" 70
   s" error[E-BAD-STORAGE]: the type of `CS-QN` may hold a linear value" SUBJECT:REJECTED? TTRUE
   s" TYPED-VARIABLE CS-QN [ R [ R -- S ] -- S ]" 70
   s" = evaluated: TYPED-VARIABLE CS-QN [ R [ R -- S ] -- S ]" SUBJECT:REJECTED? TTRUE
   s" TYPED-VARIABLE CS-QV CHECKER-SOUNDNESS:tailvals<[ -- S ]>" SRC$ 70
   s" error[E-BAD-STORAGE]: the type of `CS-QV` may hold a linear value" SUBJECT:REJECTED? TTRUE
   s" TYPED-VARIABLE CS-QVV CHECKER-SOUNDNESS:tailvals<CHECKER-SOUNDNESS:tailvals<[ -- S ]>>" SRC$ 70
   s" error[E-BAD-STORAGE]: the type of `CS-QVV` may hold a linear value" SUBJECT:REJECTED? TTRUE
   s" a cell over a callable that names a row is rejected at its declaration" T-LABEL
   s" TYPED-VARIABLE CS-QR [ R -- R ]" 70
   s" error[E-BAD-STORAGE]: the type of `CS-QR` names a row" SUBJECT:REJECTED? TTRUE
   SUBJECT:ERR$ s" ^^^^^^^^^^ stored type names row `R`" STR:CONTAINS? TTRUE
   SUBJECT:ERR$ s" = help: write the quotation without row names, such as `[ n -- n ]`: it runs on any stack; name a callable that shares a row with its callback with `defer`" STR:CONTAINS? TTRUE
   s" require src/lib/task.f TASK:+USER CS-QU [ R -- R ]" 70
   s" error[E-BAD-STORAGE]: the type of `CS-QU` names a row" SUBJECT:REJECTED? TTRUE
   s" TYPED-VARIABLE CS-QM [ R [ R -- R ] -- R ]" 70
   s" error[E-BAD-STORAGE]: the type of `CS-QM` names a row" SUBJECT:REJECTED? TTRUE
   s" TYPED-VARIABLE CS-QS [ R [ S -- S ] -- R ]" 70
   s" stored type names row `R`" SUBJECT:REJECTED? TTRUE
   s" 2 TYPED-BUFFER CS-QT [ R -- R ]" 70
   s" error[E-BAD-STORAGE]: the type of `CS-QT` names a row" SUBJECT:REJECTED? TTRUE
   s" TYPED-VARIABLE CS-QH CHECKER-SOUNDNESS:tailhook<[ R -- R ]>" SRC$ 70
   s" error[E-BAD-STORAGE]: the type of `CS-QH` names a row" SUBJECT:REJECTED? TTRUE
   \ Admitted, the second callback would reach the minted token and print 4.
   s" TYPED-VARIABLE CS-QF [ R [ R -- R ] [ S -- S ] -- R ] : CS-BOTH ( R [ R -- R ] [ R -- R ] -- R ) >r execute r> execute ; : CS-STB ( ^[ R [ R -- R ] [ R -- R ] -- R ] -- ) ['] CS-BOTH swap ! ; CS-QF CS-STB : CS-T ( -- ) 3 CSLN:SOME [: ;] [: swap 1 + swap ;] CS-QF @ execute CSLN:TAKE . ; CS-T" SRC$ 70
   s" error[E-BAD-STORAGE]: the type of `CS-QF` names a row" SUBJECT:REJECTED? TTRUE
   s" a cell another rule rejects reports that rule, not its rows" T-LABEL
   s" TYPED-VARIABLE CS-QP ^[ R -- R ]" 70
   s" error[E-BAD-STORAGE]: the type of `CS-QP` is one its definer cannot store" SUBJECT:REJECTED? TTRUE
   s" a cell over a callable with implicit rows still loads" T-LABEL
   s" NEWTYPE cs-coll n NEWTYPE cs-item n TYPED-VARIABLE CS-QC [ cs-coll [ cs-item -- ] -- ]" 0
      SUBJECT:EXITED? TTRUE
   s" a pair that only compares a literal's tail leaves it to the pair that binds it" T-LABEL
   \ The join of the four literals splits [: ;]'s tail onto both sides of a term;
   \ the pair of that term with itself binds nothing, whichever literal comes first.
   s" defer CS-RW ( -- renders ) TYPED-VARIABLE CS-KR [ -- renders ] : CS-T2 ( [ -- renders ] -- ) drop ; : CS-P4 ( a a a a -- a ) 2drop drop ; : CS-DAI ( -- ) [: dup CS-T2 ;] [: CS-KR ! [: ;] ;] [: ;] [: drop [: ;] ;] CS-P4 [: CS-RW ;] swap execute CS-KR ! ;" 0
      SUBJECT:EXITED? TTRUE
   \ Stored in a cell typed [ -- ], the rendering callable is still rejected.
   s" defer CS-RW ( -- renders ) TYPED-VARIABLE CS-KR [ -- renders ] TYPED-VARIABLE CS-K0 [ -- ] : CS-T2 ( [ -- renders ] -- ) drop ; : CS-P3 ( a a a -- a ) 2drop ; : CS-U1 ( -- ) [: dup CS-T2 ;] [: CS-K0 ! [: ;] ;] [: ;] CS-P3 [: CS-RW ;] swap execute CS-KR ! ;" 70
      s" error[E-MISMATCH]: this quotation does more than the type that keeps it states" SUBJECT:REJECTED? TTRUE
   \ The pair is judged by what the keeping cell admits, which the expected row shows.
   SUBJECT:ERR$ s\" = expected: [ -- ]\n" STR:CONTAINS? TTRUE
   s" quotations that met are judged by the types that keep them, and charged where one runs" T-LABEL
   \ One literal of the join runs what it is handed, so the outer literal renders.
   s" defer CS-RW ( -- renders ) TYPED-VARIABLE CS-KR [ -- renders ] TYPED-VARIABLE CS-K0 [ -- ] : CS-T1E ( [ -- ] -- ) execute ; : CS-P2 ( a a -- a ) drop ; : CS-S3 ( -- ) [: [: dup CS-T1E ;] [: CS-KR ! [: ;] ;] CS-P2 [: CS-RW ;] swap execute CS-KR ! ;] CS-K0 ! ;" 70
      s\" = found: [ -- renders ] ^[ -- ]\n" SUBJECT:REJECTED? TTRUE
   \ The cell keeps both literals; the one that runs its input renders.
   s" TYPED-VARIABLE CS-KR [ -- renders ] TYPED-VARIABLE CS-X [ [ -- renders ] -- [ -- ] ] : CS-T1E ( [ -- ] -- ) execute ; : CS-P2 ( a a -- a ) drop ; : CS-X8 ( -- ) [: CS-KR ! [: ;] ;] [: CS-T1E [: ;] ;] CS-P2 CS-X ! ;" 70
      s" error[E-MISMATCH]: this quotation does more than the type that keeps it states" SUBJECT:REJECTED? TTRUE
   \ Stored through a generic pointee, the joined literal that runs its input runs what the cell hands it.
   s" TYPED-VARIABLE CS-KR [ -- renders ] TYPED-VARIABLE CS-XR [ [ -- renders ] -- ] : CS-T1E ( [ -- ] -- ) execute ; : CS-P2 ( a a -- a ) drop ; : CS-PUT ( ^a a -- ) swap ! ; : CS-X1 ( -- ) CS-XR [: CS-T1E ;] [: CS-KR ! ;] CS-P2 CS-PUT ;" 70
      s" error[E-MISMATCH]: this quotation does more than the type that keeps it states" SUBJECT:REJECTED? TTRUE
   s" TYPED-VARIABLE CS-KR [ -- renders ] TYPED-VARIABLE CS-XR [ [ -- renders ] -- ] : CS-T1E ( [ -- ] -- ) execute ; : CS-PUT2 ( ^a a a -- ) drop swap ! ; : CS-K2 ( -- ) CS-XR [: CS-T1E ;] [: CS-KR ! ;] CS-PUT2 ;" 70
      s" error[E-MISMATCH]: this quotation does more than the type that keeps it states" SUBJECT:REJECTED? TTRUE
   \ A word input that keeps a quotation met with one that ran is not a run: `!` charges no hander.
   s" defer CS-RW ( -- renders ) TYPED-VARIABLE CS-K0 [ -- ] TYPED-VARIABLE CS-KR [ -- renders ] : CS-T1E ( [ -- ] -- ) execute ; : CS-S ( bool [ -- ] [ -- renders ] -- ) {: f q k :} q CS-T1E f if q else k then CS-KR ! ; : CS-Y1 ( -- ) [: true [: ;] [: CS-RW ;] CS-S ;] CS-K0 ! ;" 0
      SUBJECT:EXITED? TTRUE
   s" defer CS-RW ( -- renders ) TYPED-VARIABLE CS-KR [ -- renders ] TYPED-VARIABLE CS-KB [ bool -- ] : CS-T1 ( [ -- ] -- ) drop ; : CS-Y3 ( -- ) [: [: ;] dup CS-T1 swap if drop [: CS-RW ;] then CS-KR ! ;] CS-KB ! ;" 0
      SUBJECT:EXITED? TTRUE
   \ CS-MK returns one of two literals keeping its input: its record saves its input's flows to both.
   s" defer CS-RW ( -- renders ) TYPED-VARIABLE CS-KR [ -- renders ] TYPED-VARIABLE CS-K0 [ -- ] : CS-P2 ( a a -- a ) drop ; : CS-MK [: dup CS-K0 ! ;] [: dup CS-KR ! ;] CS-P2 ; : CS-Z ( -- ) [: CS-RW ;] CS-MK execute drop ;" 70
      s" error[E-MISMATCH]: this quotation does more than the type that keeps it states" SUBJECT:REJECTED? TTRUE
   \ The literal CS-MK4 returns may be the one it was handed, which then lands in CS-K0.
   s" defer CS-RW ( -- renders ) TYPED-VARIABLE CS-K0 [ -- ] : CS-P2 ( a a -- a ) drop ; : CS-MK4 [: drop [: CS-RW ;] ;] [: dup CS-K0 ! ;] CS-P2 ; : CS-Z4 ( -- ) [: ;] CS-MK4 execute CS-K0 ! ;" 70
      s" error[E-MISMATCH]: this quotation does more than the type that keeps it states" SUBJECT:REJECTED? TTRUE
   \ A rejection names its rule by its own pairs: CS-PR's stores leave no rule to CS-H's flows.
   s" TYPED-VARIABLE CS-XPR [ [ -- parses ] -- renders ] TYPED-VARIABLE CS-YR [ [ [ -- renders ] -- ] -- ] : CS-PR ( -- ) CS-YR @ CS-YR ! ; : CS-H ( [ [ [ -- ] -- ] -- parses ] -- [ -- renders parses ] ) dup CS-YR ! CS-XPR @ swap execute [: ;] ;" 70
      s" error[E-MISMATCH]: this quotation does more than the type that keeps it states" SUBJECT:REJECTED? TTRUE
   SUBJECT:ERR$ s" ^ kept here" STR:CONTAINS? TTRUE
   \ A declared input's record states its declaration, not the quotations the body met it with.
   s" defer CS-RW ( -- renders ) TYPED-VARIABLE CS-K0 [ -- ] : CS-S1 ( bool [ -- renders ] [ -- ] -- ) {: f k q :} f if k else q then drop  q CS-K0 ! ; : CS-A1 ( -- ) true [: CS-RW ;] [: ;] CS-S1 ;" 0
      SUBJECT:EXITED? TTRUE
   \ A pair no keeper judged shows the declared input's own facts.
   s" TYPED-VARIABLE CS-K0 [ -- ] : CS-T2K ( n [ -- renders ] -- ) 2drop ; : CS-R4 ( -- ) CS-K0 [: ;] dup CS-K0 ! CS-T2K ;" 70
      s" error[E-MISMATCH]: `CS-T2K` takes n [ -- renders ]" SUBJECT:REJECTED? TTRUE
   SUBJECT:ERR$ s\" = expected: n [ -- renders ]\n" STR:CONTAINS? TTRUE
   s" the help for a cell's quotation reads the same whether its copy was passed on or dropped" T-LABEL
   s" TYPED-VARIABLE CS-XPP [ [ -- parses ] -- parses ] : CS-RP ( [ [ -- parses ] -- parses ] -- ) drop ; : CS-RR ( [ [ -- renders ] -- renders ] -- ) drop ; : CS-Z7 ( -- ) CS-XPP @ dup CS-RP CS-RR ;" 70
      s" error[E-MISMATCH]: the type this quotation is passed as hands it a quotation its input type does not allow" SUBJECT:REJECTED? TTRUE
   SUBJECT:ERR$ s\" = help: state `renders` in the input `[ -- parses ]` of the quotation's type, or pass it as a type whose input states no `renders`\n" STR:CONTAINS? TTRUE
   s" defer CS-RW ( -- renders ) TYPED-VARIABLE CS-XPP [ [ -- parses ] -- parses ] : CS-RR ( [ [ -- renders ] -- renders ] -- ) [: CS-RW ;] swap execute ; : CS-Z8 ( -- ) CS-XPP @ dup drop CS-RR ;" 70
      s" error[E-MISMATCH]: the type this quotation is passed as hands it a quotation its input type does not allow" SUBJECT:REJECTED? TTRUE
   SUBJECT:ERR$ s\" = help: state `renders` in the input `[ -- parses ]` of the quotation's type, or pass it as a type whose input states no `renders`\n" STR:CONTAINS? TTRUE ;


: CALLABLE-SOUND ( -- )
   s" and the sound shapes still certify" T-LABEL
   s" CS-K50 ( R [ R -- R [ R -- R [ -- B ] ] ] -- B ) CHECKER-SOUNDNESS:TAIL-N3" CHECK-QUIET-CANDIDATE! -1 T=
   s" CS-K51 ( R [ R [ R [ -- S ] -- S ] -- S ] -- S ) CHECKER-SOUNDNESS:TAIL-D3" CHECK-QUIET-CANDIDATE! -1 T=
   s" CS-K52 ( R [ R [ R [ -- B ] -- B ] -- B ] -- B ) CHECKER-SOUNDNESS:TAIL-D3" CHECK-QUIET-CANDIDATE! -1 T=
   s" CS-K53 ( R [ R -- R [ R [ R [ -- S ] -- S ] -- S ] ] -- S ) CHECKER-SOUNDNESS:TAIL-M4" CHECK-QUIET-CANDIDATE! -1 T=
   s" CS-K54 ( R -- R [ R [ -- B ] -- B ] ) [: CHECKER-SOUNDNESS:TAIL-ONCE ;]" CHECK-QUIET-CANDIDATE! -1 T=
   s" CS-K55 ( R -- R [ R -- R n ] ) [: 1 ;]" CHECK-QUIET-CANDIDATE! -1 T=
   s" CS-K56 ( R [ -- B ] -- B ) CHECKER-SOUNDNESS:TAIL-T1" CHECK-QUIET-CANDIDATE! -1 T=
   s" CS-K57 ( -- ) [: ;] CHECKER-SOUNDNESS:TAIL-U1" CHECK-QUIET-CANDIDATE! -1 T=
   s" CS-K59 ( R [ R -- S ] n -- S ) dup 0 <> IF 1 - RECURSE EXIT THEN drop execute" CHECK-QUIET-CANDIDATE! -1 T=
   s" CS-K60 ( R [ -- S ] n -- S ) dup 0 <> IF 1 - CHECKER-SOUNDNESS:TAIL-RC3 EXIT THEN drop execute" CHECK-QUIET-CANDIDATE! -1 T=
   s" CS-K61 ( R [ -- ] n -- R ) dup 0 <> IF 1 - >r 7 swap r> RECURSE drop EXIT THEN drop execute" CHECK-QUIET-CANDIDATE! -1 T=
   s" CS-K62 ( A -- A ) [: ;] CHECKER-SOUNDNESS:TAIL-KEEP" CHECK-QUIET-CANDIDATE! -1 T=
   s" CS-K64 ( x -- x ) [: ;] CHECKER-SOUNDNESS:TAIL-UNDER" CHECK-QUIET-CANDIDATE! -1 T=
   s" CS-K66 ( A -- A ) [: ;] dup CHECKER-SOUNDNESS:TAIL-KEEP CHECKER-SOUNDNESS:TAIL-NAMED" CHECK-QUIET-CANDIDATE! -1 T=
   \ A literal demanding a named row is a value: its own row instantiates.
   s" CS-K67 ( ^[ [ -- S ] -- S ] -- ) [: CHECKER-SOUNDNESS:TAIL-NAMED ;] swap !" CHECK-QUIET-CANDIDATE! -1 T=
   \ A loaded callable is provided whatever its cell declares.
   s" CS-K68 ( x -- x n ) CHECKER-SOUNDNESS:TAIL-QA @ CHECKER-SOUNDNESS:TAIL-NAMED" CHECK-QUIET-CANDIDATE! -1 T=
   s" CS-K69 ( R [ -- S ] ^[ -- S ] -- R ) !" CHECK-QUIET-CANDIDATE! -1 T=
   s" CS-K70 ( ^[ [ -- S ] -- S ] -- ) ['] CHECKER-SOUNDNESS:TAIL-ONCE swap !" CHECK-QUIET-CANDIDATE! -1 T= ;


\ Source src, run as the subject, is rejected at word w for installing a
\ callable whose types someone else chose; SUBJECT:ERR$ holds the rejection.
: CALLER-TYPED ( str str -- ) {: src:str w:str :}
   src 70 s" error[E-CALLABLE-NARROW]" SUBJECT:REJECTED? TTRUE
   SUBJECT:ERR$ w STR:CONTAINS? TTRUE
   SUBJECT:ERR$ s" = evaluated: " STR:CONTAINS? TTRUE
   SUBJECT:ERR$ s" typed by the caller" STR:CONTAINS? TTRUE ;

\ Source src, run as the subject, is rejected where it calls CS-WK with a
\ narrower callable, not where CS-WK installs it.
: CALL-NARROW ( str -- ) {: src:str :}
   src 70 s" error[E-MISMATCH]: `CS-WK` takes " SUBJECT:REJECTED? TTRUE
   SUBJECT:ERR$ s" [ -- ]; the stack holds " STR:CONTAINS? TTRUE ;

: CALLER-INSTALLS ( -- )
   s" a word installs no callable whose types its caller chose" T-LABEL
   s" defer CS-DN ( c -- c ) : CS-K151 ( [ c -- c ] -- ) is CS-DN ;" s" CS-K151" CALLER-TYPED
   SUBJECT:ERR$ s" error[E-CALLABLE-NARROW]: `CS-K151`'s caller chooses this callable's types, so it may not work for every type `CS-DN` runs on" STR:CONTAINS? TTRUE
   SUBJECT:ERR$ s" expected: [ a -- a ]" STR:CONTAINS? TTRUE
   SUBJECT:ERR$ s" found: [ c -- c ], typed by `CS-K151`'s caller" STR:CONTAINS? TTRUE
   SUBJECT:ERR$ s" help: install a quotation or word made in `CS-K151`, or declare `CS-DN` with the types `CS-K151` takes" STR:CONTAINS? TTRUE
   s" defer CS-DN ( c -- c ) : CS-K152 is CS-DN ;" s" CS-K152" CALLER-TYPED
   SUBJECT:ERR$ s" found: [ c -- c ], typed by `CS-K152`'s caller" STR:CONTAINS? TTRUE
   s" defer CS-DN ( c -- c ) : CS-K153 {: q :} [: q is CS-DN ;] execute ;" s" CS-K153" CALLER-TYPED
   SUBJECT:ERR$ s" found: a, typed by `CS-K153`'s caller" STR:CONTAINS? TTRUE
   s" defer CS-DN ( c -- c ) : CS-K154 ( ^[ c -- c ] -- ) @ is CS-DN ;" s" CS-K154" CALLER-TYPED
   s" defer CS-DN ( c -- c ) : CS-K155 ( [ c -- c ] n -- ) dup 0= IF drop is CS-DN ELSE 1- nip [: drop 5 ;] swap RECURSE THEN ;"
      s" CS-K155" CALLER-TYPED
   s" defer CS-DN ( c -- c ) : CS-K156 ( -- ) [: is CS-DN ;] drop ;" s" CS-K156" CALLER-TYPED
   SUBJECT:ERR$ s" error[E-CALLABLE-NARROW]: whoever runs this quotation chooses this callable's types, so it may not work for every type `CS-DN` runs on" STR:CONTAINS? TTRUE
   SUBJECT:ERR$ s" found: [ c -- c ], typed by whoever runs this quotation" STR:CONTAINS? TTRUE
   s" defer CS-DN ( c -- c ) : CS-PAIR ( a a -- a ) drop ; : CS-K157 ( [ c -- c ] -- ) {: q :} [: q CS-PAIR is CS-DN ;] drop ;"
      s" CS-K157" CALLER-TYPED
   SUBJECT:ERR$ s" typed by `CS-K157`'s caller" STR:CONTAINS? TTRUE
   s" defer CS-DN ( c -- c ) : CS-K158 ( [ -- [ c -- c ] ] -- ) execute is CS-DN ;" s" CS-K158" CALLER-TYPED
   s" defer CS-DN ( c -- c ) : CS-K159 ( [ c -- c ] -- ) {: q :} [: q is CS-DN ;] execute ;" s" CS-K159" CALLER-TYPED
   SUBJECT:ERR$ s" typed by `CS-K159`'s caller" STR:CONTAINS? TTRUE
   s" defer CS-RD ( R [ R -- R ] -- R ) : CS-K160 ( [ R [ R -- R ] -- R ] -- ) is CS-RD ;" s" CS-K160" CALLER-TYPED
   SUBJECT:ERR$ s" found: [ R [ R -- R ] -- R ], typed by `CS-K160`'s caller" STR:CONTAINS? TTRUE
   s" defer CS-DE ( -- ) : CS-K168 ( [ R -- R ] -- ) is CS-DE ;" s" CS-K168" CALLER-TYPED
   SUBJECT:ERR$ s" found: [ R -- R ], typed by `CS-K168`'s caller" STR:CONTAINS? TTRUE
   SUBJECT:ERR$ s" help: write the parameter as `[ -- ]`: without a row name it runs on any stack" STR:CONTAINS? TTRUE
   s" defer CS-DE ( -- ) : CS-SELF ( R -- R [ R -- R ] ) [: ;] ; : CS-K188 ( -- ) CS-SELF is CS-DE ;" s" CS-K188" CALLER-TYPED
   SUBJECT:ERR$ s" help: install a quotation or word made in `CS-K188`" STR:CONTAINS? TTRUE
   s" defer CS-DE ( -- ) : CS-PASS ( R [ R -- R ] -- R [ R -- R ] ) ; : CS-K189 ( -- ) [: ;] CS-PASS is CS-DE ;" s" CS-K189" CALLER-TYPED
   SUBJECT:ERR$ s" help: install a quotation or word made in `CS-K189`" STR:CONTAINS? TTRUE
   s" defer CS-DN ( c -- c ) : CS-K169 ( [ c -- c ] -- ) >r 1 drop r> is CS-DN ;" s" CS-K169" CALLER-TYPED
   s" defer CS-DN ( c -- c ) : CS-K170 ( [ c -- c ] -- ) [: ;] catch drop is CS-DN ;" s" CS-K170" CALLER-TYPED
   s" defer CS-DN ( c -- c ) : CS-K176 ( -- ) create does> ( [ c -- c ] -- ) drop is CS-DN ;" s" CS-K176" CALLER-TYPED
   SUBJECT:ERR$ s" found: [ c -- c ], typed by the caller of a word `CS-K176` creates" STR:CONTAINS? TTRUE
   s" a callable narrower than its defer is rejected with both effects" T-LABEL
   s" defer CS-DD ( c c -- c c ) : CS-K190 ( -- ) [: drop dup ;] is CS-DD ;"
      70 s" error[E-CALLABLE-NARROW]: the callable works on fewer types than `CS-DD` runs on" SUBJECT:REJECTED? TTRUE
   SUBJECT:ERR$ s" expected: [ A c c -- A c c ]" STR:CONTAINS? TTRUE
   SUBJECT:ERR$ s" found: [ B a b -- B a a ]" STR:CONTAINS? TTRUE
   s" a word that installs its parameter publishes a callable for any stack, checked at its callers" T-LABEL
   s" defer CS-DE ( -- ) : CS-WK is CS-DE ; : CS-G ( -- ) [: 1 + ;] CS-WK ; CS-G" CALL-NARROW
   s" defer CS-DE ( -- ) : CS-WK swap IF dup is CS-DE THEN 1 swap execute drop ; : CS-G ( -- ) true [: 1 + ;] CS-WK ; CS-G" CALL-NARROW
   s" defer CS-DR ( R -- R ) : CS-WK is CS-DR ; : CS-G ( -- ) [: 1 + ;] CS-WK ; CS-G" CALL-NARROW
   S\" defer CS-DE ( -- ) : CS-WK is CS-DE ; : CS-G ( -- ) [: 4 . ;] CS-WK ; CS-G CS-DE : CS-W2E is CS-DE ; : CS-W3E ( [ -- ] -- ) CS-W2E ; : CS-K171 ( [ -- ] n -- ) 0 ?do dup is CS-DE loop drop ; : CS-K172 ( -- ) [: 6 . ;] CS-W3E CS-DE [: 7 . ;] 2 CS-K171 CS-DE ; CS-K172 : CS-WK8 ( [ -- ] -- ) is CS-DE ; : CS-K173 ( -- ) [: 8 . ;] CS-WK8 ; CS-K173 CS-DE"
      0 RUNS
   SUBJECT:OUT$ s\" 4\n6\n7\n8\n" T$=
   s" a callable made where it is installed, or a defer without type variables, takes it" T-LABEL
   s" defer CS-DN ( c -- c ) : CS-ID ( b -- b ) ; : CS-K161 ( -- ) [: ;] is CS-DN ; : CS-K162 ( -- ) ['] CS-ID is CS-DN ; : CS-PICK4 ( [ c -- c ] bool -- [ c -- c ] ) IF drop [: ;] dup is CS-DN THEN ; : CS-K163 ( -- n ) 3 [: drop 5 ;] false CS-PICK4 execute ; : CS-MKQ ( -- [ c -- c ] ) [: ;] dup is CS-DN ; : CS-PICKQ ( [ c -- c ] bool -- [ c -- c ] ) IF drop CS-MKQ THEN ; : CS-K164 ( -- n ) 3 [: drop 5 ;] true CS-PICKQ execute ; defer CS-NG ( n -- n ) : CS-K165 ( [ n -- n ] -- ) is CS-NG ; : CS-K166 ( n -- ) 0 ?do [: ;] dup is CS-DN 3 swap execute drop loop ; CS-K161 7 CS-DN . CS-K163 . CS-K164 . 2 CS-K166"
      0 RUNS
   SUBJECT:OUT$ s\" 7\n5\n3\n" T$=
   s" defer CS-DR ( R -- R ) : CS-MK0 ( -- [ R -- R ] ) [: ;] ; : CS-K174 ( bool -- n ) CS-MK0 dup is CS-DR swap IF drop [: 1 + ;] THEN 1 swap execute ; true CS-K174 ."
      0 RUNS
   SUBJECT:OUT$ s\" 2\n" T$=
   s" defer CS-RQ ( -- ^CHECKER-SOUNDNESS:point ) : CS-K175 ( [ -- ^CHECKER-SOUNDNESS:point ] -- ) is CS-RQ ;" SRC$ 0 RUNS
   s" a word that only runs its quotation parameter takes a narrower one" T-LABEL
   s" : CS-RUNQ ( [ c -- c ] c -- c ) swap execute ; : CS-K167 ( -- n ) [: drop 5 ;] 3 CS-RUNQ ;" 0 RUNS ;

\ Source src, run as the subject, is rejected for a callable the next pass
\ installs in CS-DN, with caret line at under the back edge.
: NEXT-PASS ( str str -- ) {: src:str at:str :}
   src 70
   s" error[E-LOOP-CARRIED]: the next pass installs in `CS-DN` a callable that no longer works for every type `CS-DN` runs on"
   SUBJECT:REJECTED? TTRUE
   SUBJECT:ERR$ at STR:CONTAINS? TTRUE
   SUBJECT:ERR$ s" = help: install before the loop, or make the callable inside the pass" STR:CONTAINS? TTRUE ;

: CARRIED-KEEPS ( -- )
   s" a keep the next pass makes with a callable the back edge narrowed is rejected there" T-LABEL
   s" defer CS-DN ( c -- c ) : CS-MKC ( -- [ c -- c ] ) [: ;] ; : CS-K177 ( [ c -- c ] n -- ) CS-MKC swap 0 ?do is CS-DN dup loop 2drop ;" s" ^^^^ the next pass installs it" NEXT-PASS
   SUBJECT:ERR$ s" = expected: [ a -- a ]" STR:CONTAINS? TTRUE
   SUBJECT:ERR$ s" = found: [ c -- c ]" STR:CONTAINS? TTRUE
   s" defer CS-DN ( c -- c ) : CS-MKC ( -- [ c -- c ] ) [: ;] ; : CS-K178 ( [ c -- c ] n -- ) CS-MKC swap begin >r is CS-DN dup r> 1- dup 0= until drop 2drop ;" s" ^^^^^ the next pass installs it" NEXT-PASS
   s" defer CS-DN ( c -- c ) : CS-MKC ( -- [ c -- c ] ) [: ;] ; : CS-K179 ( n -- ) CS-MKC swap 0 ?do dup is CS-DN 3 over execute drop drop [: drop 5 ;] loop drop ;" s" ^^^^ the next pass installs it" NEXT-PASS
   SUBJECT:ERR$ s" = found: [ n -- n ]" STR:CONTAINS? TTRUE
   s" a keep the next pass makes with a callable the pass itself ran is rejected, though sound" T-LABEL
   s" defer CS-DN ( c -- c ) : CS-MKC ( -- [ c -- c ] ) [: ;] ; : CS-K180 ( n -- ) CS-MKC swap 0 ?do dup is CS-DN 3 over execute drop loop drop ;" s" ^^^^ the next pass installs it" NEXT-PASS
   s" a keep narrowed in a nested loop, a while loop, a loop left by exit or a +loop is rejected at its back edge" T-LABEL
   s" defer CS-DN ( c -- c ) : CS-MKC ( -- [ c -- c ] ) [: ;] ; : CS-K183 ( n -- ) CS-MKC swap 0 ?do 1 0 ?do dup is CS-DN drop [: 1 + ;] loop loop drop ;" s" ^^^^ the next pass installs it" NEXT-PASS
   s" defer CS-DN ( c -- c ) : CS-MKC ( -- [ c -- c ] ) [: ;] ; : CS-K184 ( n -- ) CS-MKC swap begin dup 0 > while 1- swap dup is CS-DN drop [: 1 + ;] swap repeat 2drop ;" s" ^^^^^^ the next pass installs it" NEXT-PASS
   s" defer CS-DN ( c -- c ) : CS-MKC ( -- [ c -- c ] ) [: ;] ; : CS-K185 ( n -- ) CS-MKC swap begin dup 0= if 2drop exit then 1- swap dup is CS-DN drop [: 1 + ;] swap again ;" s" ^^^^^ the next pass installs it" NEXT-PASS
   s" defer CS-DN ( c -- c ) : CS-MKC ( -- [ c -- c ] ) [: ;] ; : CS-K186 ( n -- ) CS-MKC swap 0 ?do dup is CS-DN drop [: 1 + ;] 2 +loop drop ;" s" ^^^^^ the next pass installs it" NEXT-PASS
   s" defer CS-DN ( -- ) : CS-MK0 ( -- [ R -- R ] ) [: ;] ; : CS-K187 ( n -- ) CS-MK0 swap 0 ?do dup is CS-DN drop [: 1 + ;] loop drop ; 2 CS-K187 3 CS-DN ." s" ^^^^ the next pass installs it" NEXT-PASS
   s" a keep carried unnarrowed, or made inside the pass, loads" T-LABEL
   s" defer CS-DN ( c -- c ) : CS-MKC ( -- [ c -- c ] ) [: ;] ; : CS-K181 ( n -- ) CS-MKC swap 0 ?do dup is CS-DN loop drop ; : CS-K182 ( n -- ) 0 ?do CS-MKC dup is CS-DN 3 swap execute drop loop ; 2 CS-K181 7 CS-DN . 2 CS-K182 8 CS-DN ."
      0 RUNS
   SUBJECT:OUT$ s\" 7\n8\n" T$= ;



: RETURN-ROW ( -- )
   s" a read below the definition's own return frame is rejected" T-LABEL
   s" CS-R1 ( -- n ) r@" CHECK-QUIET-CANDIDATE! 0 T=
   s" CS-R2 ( -- n n ) 2r@" CHECK-QUIET-CANDIDATE! 0 T=
   s" CS-R3 ( n -- n n n ) >r 2r@ r>" CHECK-QUIET-CANDIDATE! 0 T=
   s" a pop below the frame is a borrow even when the balance is restored" T-LABEL
   s" CS-R4 ( -- n ) r> dup >r" CHECK-QUIET-CANDIDATE! 0 T=
   s" CS-R5 ( -- n n ) 2r> 2dup 2>r" CHECK-QUIET-CANDIDATE! 0 T=
   s" a quotation cannot borrow on the definition's behalf" T-LABEL
   s" CS-R6 ( -- n ) [: r> dup >r ;] execute" CHECK-QUIET-CANDIDATE! 0 T=
   s" CS-R7 ( n -- n ) [: drop r@ ;] catch drop" CHECK-QUIET-CANDIDATE! 0 T=
   s" CS-R7B ( n -- n ) [: 1 + ;] catch drop" CHECK-QUIET-CANDIDATE! -1 T=
   s" a product below the frame cannot be borrowed by a pair read" T-LABEL
   s" CS-R8 ( CHECKER-SOUNDNESS:point -- n CHECKER-SOUNDNESS:point ) >r 2r@ r> drop"
      CHECK-QUIET-CANDIDATE! 0 T=
   s" cells this definition pushed may be read" T-LABEL
   s" CS-R9 ( n -- n n ) >r r@ r>" CHECK-QUIET-CANDIDATE! -1 T=
   s" CS-R10 ( n n -- n n n n ) 2>r 2r@ 2r>" CHECK-QUIET-CANDIDATE! -1 T=
   s" CS-R11 ( n -- n n ) >r begin r@ 0= until r@ r>" CHECK-QUIET-CANDIDATE! -1 T=
   s" CS-R12 ( CHECKER-SOUNDNESS:point -- CHECKER-SOUNDNESS:point CHECKER-SOUNDNESS:point ) >r r@ r>"
      CHECK-QUIET-CANDIDATE! -1 T=
   s" a signature may not declare a return cell" T-LABEL
   s" CS-R13 ( R | S n -- R n | S n ) r@" CHECK-QUIET-CANDIDATE! 0 T= ;

\ An R-to-S quotation is the only way to S: a body that never runs it on some
\ path unifies the declared rows, and the caller could pick any S.
: ROW-QUANTIFIERS ( -- )
   s" a body that drops its R-to-S quotation is rejected" T-LABEL
   s" CS-W1 ( R [ R -- S ] -- S ) drop" CHECK-QUIET-CANDIDATE! 0 T=
   s" CS-W2 ( R CHECKER-SOUNDNESS:point [ R CHECKER-SOUNDNESS:point -- S CHECKER-SOUNDNESS:point ] -- S CHECKER-SOUNDNESS:point ) drop"
      CHECK-QUIET-CANDIDATE! 0 T=
   s" CS-W3 ( R f [ R -- S ] -- S ) swap IF execute ELSE drop THEN"
      CHECK-QUIET-CANDIDATE! 0 T=
   s" CS-W4 ( R [ R -- S ] [ S -- T ] -- T ) nip execute" CHECK-QUIET-CANDIDATE! 0 T=
   s" a declared row stays distinct from the unnamed row" T-LABEL
   s" CS-W5 ( R n -- ) drop" CHECK-QUIET-CANDIDATE! 0 T=
   s" a declared row is not given fixed cells" T-LABEL
   s" CS-W6 ( R -- S ) 1" CHECK-QUIET-CANDIDATE! 0 T=
   s" the unnamed row is not given fixed cells either" T-LABEL
   s" CS-W10 ( R n [ R n -- ] -- ) drop" CHECK-QUIET-CANDIDATE! 0 T=
   s" CS-W11 ( R f [ R -- ] -- ) swap IF execute ELSE drop 1 THEN"
      CHECK-QUIET-CANDIDATE! 0 T=
   s" CS-W12 ( R [ R -- ] -- ) drop 1" CHECK-QUIET-CANDIDATE! 0 T=
   s" CS-W13 ( R -- ) 1" CHECK-QUIET-CANDIDATE! 0 T=
   s" CS-W14 ( R n -- )" CHECK-QUIET-CANDIDATE! 0 T=
   s" running the quotation on every path keeps the rows distinct" T-LABEL
   s" CS-W7 ( R [ R -- S ] -- S ) execute" CHECK-QUIET-CANDIDATE! -1 T=
   s" CS-W8 ( R f [ R -- S ] -- S ) swap IF execute ELSE execute THEN"
      CHECK-QUIET-CANDIDATE! -1 T=
   s" CS-W9 ( R [ R -- S ] [ S -- R ] -- R ) drop drop" CHECK-QUIET-CANDIDATE! -1 T= ;

\ A local, typed or not, never captures a cell whose width is open where it binds,
\ the word's own declared variable included: it would store one cell of a wider value.
: OPEN-WIDTH-LOCALS ( -- )
   s" a local over an open-width cell is rejected at its bind" T-LABEL
   s" : CS-L1 ( -- ) OPTION:NONE {: x:option<t> :} ;" 70
   s\" error[E-MISMATCH]: a local cannot hold a value whose width is open; `a` leaves the width of `option<a>` open\n" SUBJECT:REJECTED? TTRUE
   s" : CS-L2 ( a -- n option<a> ) OPTION:SOME {: x:option<a> :} 7 x ;" 70
   s\" error[E-MISMATCH]: a local cannot hold a value whose width is open; `a` leaves the width of `option<a>` open\n" SUBJECT:REJECTED? TTRUE
   s" : CS-L3 ( option<a> -- n option<a> ) {: o:option<a> :} 7 o ;" 70
   s\" error[E-MISMATCH]: a local cannot hold a value whose width is open; `a` leaves the width of `option<a>` open\n" SUBJECT:REJECTED? TTRUE
   s" : CS-L3U {: o:option<a> :} 7 o ;" 70
   s\" error[E-MISMATCH]: a local cannot hold a value whose width is open; `a` leaves the width of `option<a>` open\n" SUBJECT:REJECTED? TTRUE
   s" : CS-L4 ( -- ) OPTION:NONE 5 {: x:option<t> y:t :} ;" 70
   s\" error[E-MISMATCH]: a local cannot hold a value whose width is open; `a` leaves the width of `option<a>` open\n" SUBJECT:REJECTED? TTRUE
   s" : CS-L6 ( -- ) OPTION:NONE 5 OPTION:SOME {: x y :} ;" 70
   s\" error[E-MISMATCH]: a local cannot hold a value whose width is open; `a` leaves the width of `option<a>` open\n" SUBJECT:REJECTED? TTRUE
   s" a local of another type over an open-width cell is a plain mismatch" T-LABEL
   s" : CS-L9 ( a -- ) OPTION:SOME {: x:n :} ;" 70
   s\" error[E-MISMATCH]: `:}` takes n; the stack holds option<a>\n" SUBJECT:REJECTED? TTRUE
   s" CS-L5 ( ptr<s,option<a>> -- ptr<s,option<a>> ) {: p:ptr<s,option<a>> :} p"
      CHECK-QUIET-CANDIDATE! -1 T= ;

\ Text body after a pick, a nest and two quotations of different result widths.
: TWINS$ ( str -- str ) {: body:str :}
   SB-RESET
   s" : CS-P2 ( a a -- a ) drop ; : CS-TW ( a -- [ a a -- ] ) drop [: 2drop ;] ; " SB-APPEND
   s" : CS-T8 ( -- [ -- u8 ] ) [: 1 ;] ; : CS-T16 ( -- [ -- u16 ] ) [: 1 ;] ; " SB-APPEND
   body SB-APPEND  SB$ ;

\ CS-WO1 and CS-WO2 hand CS-P2 the same values, made in the other order.
: WIDTH-ORDER ( -- )
   s" a type variable met by quotations of different widths takes the type both fit, in either order" T-LABEL
   s" : CS-WO1 ( -- [ [ -- u8 ] [ -- u8 ] -- ] ) CS-T16 CS-TW dup CS-T8 CS-TW CS-P2 swap CS-P2 ;"
      TWINS$ 0 SUBJECT:EXITED? TTRUE
   s" : CS-WO2 ( -- [ [ -- u8 ] [ -- u8 ] -- ] ) CS-T8 CS-TW CS-T16 CS-TW dup rot CS-P2 swap CS-P2 ;"
      TWINS$ 0 SUBJECT:EXITED? TTRUE
   s" : CS-WO3 ( -- [ [ -- u16 ] [ -- u16 ] -- ] ) CS-T16 CS-TW dup CS-T8 CS-TW CS-P2 swap CS-P2 ;"
      TWINS$ 70
   s" CS-WO3 ends with [ [ -- u8 ] [ -- u8 ] -- ] on the stack; its signature promises [ [ -- u16 ] [ -- u16 ] -- ]"
      SUBJECT:REJECTED? TTRUE
   s" : CS-WO4 ( -- [ [ -- u16 ] [ -- u16 ] -- ] ) CS-T8 CS-TW CS-T16 CS-TW dup rot CS-P2 swap CS-P2 ;"
      TWINS$ 70
   s" CS-WO4 ends with [ [ -- u8 ] [ -- u8 ] -- ] on the stack; its signature promises [ [ -- u16 ] [ -- u16 ] -- ]"
      SUBJECT:REJECTED? TTRUE ;

: LOCALS-UNDERFLOW ( -- )
   s" a locals group that reads below the declared inputs is an underflow" T-LABEL
   s" : CS-L7 ( -- ) 5 OPTION:SOME {: a u :} ;" 70
   s\" error[E-INPUT-UNDERFLOW]: input underflow: the call takes more cells than the definition's declared inputs leave (needs 3, has 2)\n"
      SUBJECT:REJECTED? TTRUE ;

\ A loop head pairs, unopened, with a copy of its own source then handed a rendering quotation;
\ the back edge passes a keeper of [ -- ] as that head, so only the made twin pair reaches it.
: TWIN-LOOP-HEAD ( -- )
   s" a copy handed a rendering quotation reaches the keeper a back edge passes as its twin" T-LABEL
   s" defer CS-TLR ( -- renders ) TYPED-VARIABLE CS-TL0 [ -- ] : CS-TLP ( a a -- a ) drop ; : CS-TLK ( [ -- ] -- ) CS-TL0 ! ; : CS-TL1 ( -- ) [: ( [ -- renders ] -- ) execute ;] dup 2 0 do CS-TLP [: CS-TLR ;] swap execute ['] CS-TLK [: ( [ -- renders ] -- ) drop ;] loop 2drop ;" 70
   s" error[E-MISMATCH]: the type the loop started with hands this quotation a quotation its input type does not allow"
      SUBJECT:REJECTED? TTRUE ;

: SIGNATURE-END ( -- )
   s" tokens after the output side are a syntax error" T-LABEL
   s" CS-S1 ( n -- n -- n n ) dup" CHECK-QUIET-CANDIDATE! 0 T=
   s" CS-S2 ( n -- n n ) dup" CHECK-QUIET-CANDIDATE! -1 T=
   s" a quotation effect inside the signature still closes cleanly" T-LABEL
   s" CS-S3 ( n [ n -- n ] -- n ) execute" CHECK-QUIET-CANDIDATE! -1 T= ;


: WIDE-COUNT ( -- )
   s" depth and .s over a wide value or one of open width are rejected, naming the word and the value; a one-cell value is counted" T-LABEL
   s" ENUM csdone solo pair ;ENUM : CS-D2 ( -- option<a> option<a> ) OPTION:NONE OPTION:NONE ; : CS-D3 ( option<n> -- ) drop ; : CS-D5 ( -- option<n> csdone n ) CS-D2 CS-D3 CSDONE:SOLO depth ;" 70
   s" error[E-DEPTH-WIDE]: cannot count `option<n>`: it is one value held in 2 cells" SUBJECT:REJECTED? TTRUE
   s\" ENUM csdone solo pair ;ENUM : CS-D6 ( -- csdone n ) CSDONE:SOLO depth ; : CS-D7 ( -- ) CS-D6 nip 1 <> IF s\" depth counted a one-cell enum as other than 1\" 1 die THEN ; CS-D7" 0
      SUBJECT:EXITED? TTRUE
   s" true REJECTION:JSON! : CS-D4 ( -- option<n> ) 3 OPTION:SOME .s ;" 70
   s\" \"code\":\"E-DEPTH-WIDE\",\"message\":\"cannot count `option<n>`: it is one value held in 2 cells\"" SUBJECT:REJECTED? TTRUE
   s" true REJECTION:JSON! : CS-D4 ( -- option<n> ) 3 OPTION:SOME .s ;" 70
   s\" \"token\":\".s\"" SUBJECT:REJECTED? TTRUE
   s" : CS-D8 ( option<a> -- option<a> n ) depth ;" 70
   s" error[E-DEPTH-WIDE]: cannot count `option<a>`: it is one value, and how many cells it holds is not known here" SUBJECT:REJECTED? TTRUE ;

: LINEAR-LATE-COPY ( -- )
   s" a copy of a value that turns linear only at the definition's end is rejected at the copy" T-LABEL
   s" true REJECTION:JSON! DEFLINEAR cslt : CS-L1 ( -- option<cslt> option<cslt> ) OPTION:NONE dup ;" 70
   s\" \"code\":\"E-LINEAR-COPY\"" SUBJECT:REJECTED? TTRUE
   SUBJECT:ERR$ s\" \"token\":\"dup\"" STR:CONTAINS? TTRUE
   s" true REJECTION:JSON! DEFLINEAR cslt : CS-L8 ( -- [ cslt -- cslt cslt ] ) [: dup ;] ;" 70
   s\" \"code\":\"E-LINEAR-COPY\"" SUBJECT:REJECTED? TTRUE
   SUBJECT:ERR$ s\" \"token\":\"dup\"" STR:CONTAINS? TTRUE
   s" true REJECTION:JSON! DEFLINEAR wlin : CS-L23 ( -- result<n,option<wlin>> result<n,option<wlin>> ) 5 RESULT:OK dup ;" 70
   s\" \"code\":\"E-LINEAR-COPY\"" SUBJECT:REJECTED? TTRUE
   SUBJECT:ERR$ s\" \"token\":\"dup\"" STR:CONTAINS? TTRUE
   s" and of one copied twice, at the first copy" T-LABEL
   s" true REJECTION:JSON! DEFLINEAR cslt : CS-L44 ( -- option<cslt> option<cslt> option<cslt> ) OPTION:NONE dup >r r@ r> ;" 70
   s\" \"code\":\"E-LINEAR-COPY\"" SUBJECT:REJECTED? TTRUE
   SUBJECT:ERR$ s\" \"token\":\"dup\"" STR:CONTAINS? TTRUE
   s" a drop of a value that turns linear only at the definition's end is rejected at the drop" T-LABEL
   s" true REJECTION:JSON! DEFLINEAR cslt : CS-L24 ( -- [ cslt -- ] ) [: drop ;] ;" 70
   s\" \"code\":\"E-LINEAR-DROP\"" SUBJECT:REJECTED? TTRUE
   SUBJECT:ERR$ s\" \"token\":\"drop\"" STR:CONTAINS? TTRUE
   s" and one that turns linear at a later token is rejected at the copy too" T-LABEL
   s" true REJECTION:JSON! DEFLINEAR cslt : CS-L10 ( cslt -- cslt cslt ) [: dup ;] execute ;" 70
   s\" \"code\":\"E-LINEAR-COPY\"" SUBJECT:REJECTED? TTRUE
   SUBJECT:ERR$ s\" \"token\":\"dup\"" STR:CONTAINS? TTRUE
   s" a literal that calls a word copying its input is rejected at its run" T-LABEL
   s" true REJECTION:JSON! DEFLINEAR cslt : CS-L33 dup drop ; : CS-L34 ( cslt -- cslt ) [: CS-L33 ;] execute ;" 70
   s\" \"code\":\"E-LINEAR-COPY\"" SUBJECT:REJECTED? TTRUE
   SUBJECT:ERR$ s\" \"token\":\"execute\"" STR:CONTAINS? TTRUE
   s" and so is its run after one at a plain cell" T-LABEL
   s" true REJECTION:JSON! DEFLINEAR cslt : CS-L38 dup drop ; : CS-L39 ( cslt -- cslt ) [: CS-L38 ;] dup >r 1 swap execute drop r> execute ;" 70
   s\" \"code\":\"E-LINEAR-COPY\"" SUBJECT:REJECTED? TTRUE
   SUBJECT:ERR$ s\" \"column\":126" STR:CONTAINS? TTRUE
   s" a copy read off the return stack is a copy too" T-LABEL
   s" true REJECTION:JSON! DEFLINEAR cslt : CS-L11 ( -- option<cslt> option<cslt> ) OPTION:NONE >r r@ r> ;" 70
   s\" \"code\":\"E-LINEAR-COPY\"" SUBJECT:REJECTED? TTRUE
   SUBJECT:ERR$ s\" \"token\":\"r@\"" STR:CONTAINS? TTRUE
   s" true REJECTION:JSON! DEFLINEAR cslt : CS-L12 ( -- option<cslt> n option<cslt> n ) OPTION:NONE 3 2>r 2r@ 2r> ;" 70
   s\" \"code\":\"E-LINEAR-COPY\"" SUBJECT:REJECTED? TTRUE
   SUBJECT:ERR$ s\" \"token\":\"2r@\"" STR:CONTAINS? TTRUE
   s\" true REJECTION:JSON! DEFLINEAR cslt : CS-L13 ( -- option<cslt> option<str> option<cslt> option<str> ) OPTION:NONE s\" ab\" OPTION:SOME 2>r 2r@ 2r> ;" 70
   s\" \"code\":\"E-LINEAR-COPY\"" SUBJECT:REJECTED? TTRUE
   SUBJECT:ERR$ s\" \"token\":\"2r@\"" STR:CONTAINS? TTRUE
   s" true REJECTION:JSON! DEFLINEAR cslt : CS-L14 ( -- [ cslt -- option<cslt> option<cslt> ] ) [: OPTION:SOME >r r@ r> ;] ; : CS-L15 ( cslt -- option<cslt> option<cslt> ) CS-L14 execute ;" 70
   s\" \"code\":\"E-LINEAR-COPY\"" SUBJECT:REJECTED? TTRUE
   SUBJECT:ERR$ s\" \"token\":\"r@\"" STR:CONTAINS? TTRUE
   s" true REJECTION:JSON! DEFLINEAR cslt : CS-L16 ( -- [ cslt -- cslt cslt ] ) [: >r r@ r> ;] ; : CS-L17 ( cslt -- cslt cslt ) CS-L16 execute ;" 70
   s\" \"code\":\"E-LINEAR-COPY\"" SUBJECT:REJECTED? TTRUE
   SUBJECT:ERR$ s\" \"token\":\"r@\"" STR:CONTAINS? TTRUE
   s" true REJECTION:JSON! DEFLINEAR cslt : CS-L18 ( -- [ cslt n -- cslt n cslt n ] ) [: 2>r 2r@ 2r> ;] ;" 70
   s\" \"code\":\"E-LINEAR-COPY\"" SUBJECT:REJECTED? TTRUE
   SUBJECT:ERR$ s\" \"token\":\"2r@\"" STR:CONTAINS? TTRUE
   s" a quotation that copies or drops a closed linear group is rejected at that token" T-LABEL
   s" true REJECTION:JSON! DEFLINEAR cslt : CS-L19 ( option<cslt> -- option<cslt> option<cslt> ) [: dup ;] execute ;" 70
   s\" \"code\":\"E-LINEAR-COPY\"" SUBJECT:REJECTED? TTRUE
   SUBJECT:ERR$ s\" \"token\":\"dup\"" STR:CONTAINS? TTRUE
   s" true REJECTION:JSON! DEFLINEAR cslt : CS-L20 ( option<cslt> -- ) [: drop ;] execute ;" 70
   s\" \"code\":\"E-LINEAR-DROP\"" SUBJECT:REJECTED? TTRUE
   SUBJECT:ERR$ s\" \"token\":\"drop\"" STR:CONTAINS? TTRUE
   s" and one that only moves it is accepted, leaving what it moved" T-LABEL
   S\" : CS-L21 ( option<csln> -- n option<csln> ) 3 [: swap ;] execute ; : CS-L22 ( -- ) 7 CSLN:SOME CS-L21 CSLN:TAKE 7 <> swap 3 <> or IF s\" CS-L21 did not leave 3 under the option it moved\" 1 die THEN ; CS-L22" SRC$ 0
      SUBJECT:EXITED? TTRUE
   s" a literal run at a plain cell takes no wider value at a later run" T-LABEL
   s\" true REJECTION:JSON! : CS-L25 ( -- n n n str ) [: swap ;] dup >r 1 2 rot execute r> s\" ab\" 3 rot execute ;" 70
   s\" \"message\":\"`a` is one cell; `str` is 2 cells\"" SUBJECT:REJECTED? TTRUE
   SUBJECT:ERR$ s\" \"column\":98" STR:CONTAINS? TTRUE
   s\" true REJECTION:JSON! : CS-L27 ( ^n ^option<n> -- n option<n> ) swap [: @ ;] dup >r execute swap r> execute ;" 70
   s\" \"message\":\"`a` is one cell; `option<n>` is 2 cells\"" SUBJECT:REJECTED? TTRUE
   SUBJECT:ERR$ s\" \"column\":100" STR:CONTAINS? TTRUE
   s" nor is it kept where a wider value would run it" T-LABEL
   s" true REJECTION:JSON! TYPED-VARIABLE CS-SV [ str -- ] : CS-L28 ( -- ) [: drop ;] 1 over execute CS-SV ! ;" 70
   s\" \"message\":\"`a` is one cell; `str` is 2 cells\"" SUBJECT:REJECTED? TTRUE
   SUBJECT:ERR$ s\" \"token\":\"!\"" STR:CONTAINS? TTRUE
   s" a run of a literal another word gives names that word's effect" T-LABEL
   s\" true REJECTION:JSON! : CS-L36 [: swap ;] ; : CS-L37 ( -- ) s\" ab\" 3 CS-L36 execute type . cr ;" 70
   s\" \"message\":\"`a` in `CS-L36`'s effect is one cell; `str` is 2 cells\"" SUBJECT:REJECTED? TTRUE
   s" a literal run at a wider value takes no plain cell at a later run" T-LABEL
   s\" true REJECTION:JSON! : CS-L26 ( -- n str n n ) [: swap ;] dup >r s\" ab\" 3 rot execute r> 1 2 rot execute ;" 70
   s\" \"code\":\"E-MISMATCH\"" SUBJECT:REJECTED? TTRUE
   SUBJECT:ERR$ s\" \"column\":98" STR:CONTAINS? TTRUE
   s" a run at an unsigned definition's input moves the value the definition later names" T-LABEL
   S\" : CS-OPT ( option<n> -- option<n> ) ; : CS-L29 3 [: swap ;] execute CS-OPT ; : CS-L30 ( -- ) 7 OPTION:SOME CS-L29 MATCH option none OF 0 ENDOF some OF ENDOF ;MATCH 7 <> swap 3 <> or IF s\" CS-L29 did not leave 3 under the option it moved\" 1 die THEN ; CS-L30" 0
      SUBJECT:EXITED? TTRUE
   s" a literal moves an option whose quotation's effect is still open there" T-LABEL
   S\" : CS-L31 ( -- n option<[ -- n ]> ) [: 5 ;] OPTION:SOME 3 [: swap ;] execute ; : CS-L32 ( -- ) CS-L31 MATCH option none OF 0 ENDOF some OF execute ENDOF ;MATCH 5 <> swap 3 <> or IF s\" CS-L31 did not leave 3 under the option it moved\" 1 die THEN ; CS-L32" SRC$ 0
      SUBJECT:EXITED? TTRUE
   s" a literal run at two options keeps each one's quotation" T-LABEL
   S\" : CS-L41 ( option<[ -- n ]> -- n ) MATCH option none OF 0 ENDOF some OF execute ENDOF ;MATCH ; : CS-L40 ( -- n n ) [: dup drop ;] dup [: 5 ;] OPTION:SOME swap execute swap [: 7 ;] OPTION:SOME swap execute CS-L41 swap CS-L41 ; : CS-L42 ( -- ) CS-L40 5 <> swap 7 <> or IF s\" CS-L40 did not keep each option's quotation\" 1 die THEN ; CS-L42" SRC$ 0
      SUBJECT:EXITED? TTRUE
   s" and judges what the later one's quotation does" T-LABEL
   s\" true REJECTION:JSON! defer CS-RP ( -- parses ) TYPED-VARIABLE CS-KV [ -- ] : CS-L43 ( -- ) [: dup drop ;] dup [: ;] OPTION:SOME swap execute drop [: CS-RP ;] OPTION:SOME swap execute MATCH option none OF ENDOF some OF CS-KV ! ENDOF ;MATCH ;" 70
   s\" \"message\":\"this quotation does more than the type that keeps it states\"" SUBJECT:REJECTED? TTRUE ;


\ What a quotation's `@` reads through its open input meets a family value split
\ into cells, as its width cannot change: it takes the whole value, never a cell.
: SPLIT-GROUP-MOVES ( -- )
   s" a quotation's `@` of its open input takes a whole one-cell nullable, a two-cell structure and a branch join's generic nullable, and runs" T-LABEL
   S\" require src/lib/vector.f require src/lib/adt/nullable.f require src/lib/heap.f STRUCTURE cshgref DERIVE addr FIELD kind n ;STRUCTURE STRUCTURE cshgduo<a> FIELD p ^a FIELD q n ;STRUCTURE : CS-HGGET ( nullable<a> -- ^a ) MATCH nullable none OF -1 throw ENDOF some OF ENDOF ;MATCH ; : CS-HGIF ( ^VEC:vector<t> [ ^t -- bool ] -- n ) {: v:^ q :} 0 v VEC:COUNT 0 ?do v i VEC:AT q execute if 1+ then loop ; : CS-HGQ ( cshgduo<a> -- n ) CSHGDUO:UNMAKE nip ; defer CS-HGP ( -- ^nullable<a> ) variable CS-HGV : CS-HG1 ( ^VEC:vector<nullable<cshgref>> -- n ) [: @ CS-HGGET CSHGREF:KIND @ 3 = ;] CS-HGIF ; : CS-HG3 ( ^VEC:vector<cshgduo<n>> -- n ) [: @ CS-HGQ 7 = ;] CS-HGIF ; : CS-HG5 ( ^VEC:vector<nullable<n>> -- n ) [: true IF @ ELSE drop CS-HGP @ THEN NULLABLE:SOME? ;] CS-HGIF ; : CS-HG2 ( -- ) HEAP:ALLOCATOR 0 [type] cshgref VEC:NEW {: rs:^ :} HEAP:ALLOCATOR 0 [type] nullable<cshgref> VEC:NEW {: ns:^ :} 3 rs VEC:PUSH CSHGREF:KIND !  5 rs VEC:PUSH CSHGREF:KIND !  3 rs VEC:PUSH CSHGREF:KIND !  3 0 ?do rs i VEC:AT NULLABLE:SOME ns VEC:PUSH ! loop ns CS-HG1 2 <> IF s\" CS-HG1 did not count the two refs of kind 3\" 1 die THEN ; : CS-HG4 ( -- ) HEAP:ALLOCATOR 0 [type] cshgduo<n> VEC:NEW {: ds:^ :} CS-HGV 7 CSHGDUO:MAKE ds VEC:PUSH !  CS-HGV 5 CSHGDUO:MAKE ds VEC:PUSH !  CS-HGV 7 CSHGDUO:MAKE ds VEC:PUSH ! ds CS-HG3 2 <> IF s\" CS-HG3 did not count the two holding 7\" 1 die THEN ; : CS-HG6 ( -- ) HEAP:ALLOCATOR 0 [type] nullable<n> VEC:NEW {: ns:^ :} CS-HGV NULLABLE:SOME ns VEC:PUSH !  NULLABLE:NONE ns VEC:PUSH !  CS-HGV NULLABLE:SOME ns VEC:PUSH ! ns CS-HG5 2 <> IF s\" CS-HG5 did not count the two that hold a value\" 1 die THEN ; CS-HG2 CS-HG4 CS-HG6" SRC$ 0
      SUBJECT:EXITED? TTRUE ;


: KEPT-OCCURS ( -- )
   s" a call that renames a variable an occurs check read still finds it in a term holding itself" T-LABEL
   \ CS-OKEEP keeps the pointer's greatest age, the input's; each later call renames the input to a
   \ newer variable, which must take that age, or CS-OSAME's bind skips its occurs check.
   s" STRUCTURE cs-osp<a,b> FIELD ospa ^a FIELD ospb ^b ;STRUCTURE defer CS-OSP ( a b -- ^cs-osp<a,b> ) defer CS-OKEEP ( c -- c ) defer CS-OID ( c -- c ) defer CS-OSAME ( ^cs-osp<n,d> d -- ) : CS-O1 0 over CS-OSP CS-OKEEP swap CS-OID swap CS-OSAME ;" 70
   s" error[E-MISMATCH]: `CS-OSAME` takes" SUBJECT:REJECTED? TTRUE ;


: ROLLBACK-SYMBOLS ( -- )
   s" a word first read in a candidate scope keeps its effect once a later scope gives its symbol id to another word" T-LABEL
   \ A fresh hb has read no facts of LE's words. CS-RB1's scope interns LE:U64@'s
   \ symbol and binds its record to it; the scope pops, so in CS-RB2's scope
   \ LE:U64!'s read takes that id. A bind that kept the popped id would check
   \ LE:U64@ as LE:U64! and reject CS-RB2.
   S\" : CS-RB0 ( -- ) s\" CS-RB1 ( ^u8 -- n ) LE:U64@\" CHECK-QUIET-CANDIDATE! -1 <> IF s\" CS-RB1 was not certified\" 1 die THEN s\" CS-RB2 ( ^u8 n ^u8 -- n ) LE:U64! LE:U64@\" CHECK-QUIET-CANDIDATE! -1 <> IF s\" CS-RB2 was not certified\" 1 die THEN ; CS-RB0" 0
      SUBJECT:EXITED? TTRUE ;


\ PRE, then a package whose pairs' names differ only in bit 5 of a byte outside
\ A-Z, which a symbol key's fold keeps, BRACE among them; its name and the last
\ word's end in a part cell. Two words call the pairs qualified in other cases.
: FOLD-SRC$ ( str str -- str ) {: pre:str brace:str :}
   SB-RESET  pre SB-APPEND
   s" package CsFoldSymbolKeyPkg public : ABCDEFGHI[ ( -- n ) 1 ; " SB-APPEND  brace SB-APPEND
   s"  : QRSTUVW@ ( -- n ) 2 ; : QRSTUVW` ( -- bool ) true ; : XY^Z ( -- n ) 4 ; : XY~Z ( -- bool ) true ;" SB-APPEND
   s"  : É-LONG-NAME-ÀB ( -- n ) 8 ; : é-LONG-NAME-àB ( -- bool ) true ; : MiXeDcAsEnAmEsEvEnTeEnZ ( -- n ) 16 ; ;package" SB-APPEND
   s"  : CS-FOLD-SUM ( -- n ) csfoldsymbolkeypkg:abcdefghi[ CSFOLDSYMBOLKEYPKG:qrstuvw@ + cSfOlDsYmBoLkEyPkG:xy^z + csfoldsymbolkeypkg:É-long-name-Àb + CsFoldSymbolKeyPkg:mIxEdCaSeNaMeSeVeNtEeNz + ;" SB-APPEND
   s"  : CS-FOLD-ALL ( -- bool ) csfoldsymbolkeypkg:abcdefghi{ CSFOLDSYMBOLKEYPKG:qrstuvw` and cSfOlDsYmBoLkEyPkG:xy~z and csfoldsymbolkeypkg:é-long-name-àb and ;" SB-APPEND
   s\"  : CS-FOLD-RUN ( -- ) CS-FOLD-SUM 31 <> CS-FOLD-ALL 0= or IF s\" a folded name reached another word\" 1 die THEN ; CS-FOLD-RUN" SB-APPEND
   SB$ ;

: FOLDED-NAMES ( -- )
   s" names that differ only outside A-Z stay apart through qualified calls in any case" T-LABEL
   s" " s" : ABCDEFGHI{ ( -- bool ) true ;" FOLD-SRC$ 0 SUBJECT:EXITED? TTRUE
   s" so a word anding them rejects one that leaves a number" T-LABEL
   s" true REJECTION:JSON! " s" : ABCDEFGHI{ ( -- n ) 1 ;" FOLD-SRC$ 70
   s\" \"code\":\"E-MISMATCH\"" SUBJECT:REJECTED? TTRUE
   SUBJECT:ERR$ s\" \"token\":\"and\"" STR:CONTAINS? TTRUE ;


: RUN ( -- )
   T-RESET
   QUOTATION-INPUTS
   CALLABLE-TAILS
   CALLABLE-HOLDS
   CALLABLE-SOUND
   CALLER-INSTALLS
   CARRIED-KEEPS
   RETURN-ROW
   ROW-QUANTIFIERS
   OPEN-WIDTH-LOCALS
   WIDTH-ORDER
   LOCALS-UNDERFLOW
   TWIN-LOOP-HEAD
   SIGNATURE-END
   WIDE-COUNT
   LINEAR-LATE-COPY
   SPLIT-GROUP-MOVES
   KEPT-OCCURS
   ROLLBACK-SYMBOLS
   FOLDED-NAMES
   T-REPORT ;

;package

CHECKER-SOUNDNESS:RUN
