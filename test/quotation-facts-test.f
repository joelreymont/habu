\ quotation-facts-test.f - property tests of quotation facts in package
\ QUOTATION-FACTS-TEST. PROP:CHECK draws small programs over quotation values,
\ a model of what each program does judges it, and the checker must agree.
\
\ A program declares what it uses of `defer QF-RW ( -- renders )`, `defer QF-RP
\ ( -- parses )`, `: QF-PICK2 ( a a -- a ) drop ;`, the record `STRUCTURE
\ qfbox<a> FIELD v a ;STRUCTURE`, the typed cells and the runners, then up to
\ two helpers QF-H1 and QF-H2, unsigned or declared with quotation types, and
\ QF-Z ( -- ) or ( bool -- ). A cell is named for its type: QF-K is `[ -- F ]`,
\ QF-X `[ [ -- F ] -- G ]`, QF-Y one level deeper, then a letter per level,
\ innermost first: 0 none, R renders, P parses, B both. A runner QF-RUN-<cell
\ suffix> takes that type and executes it, handing a level-1 type a literal that
\ does the inner facts; an apply runner QF-AP-<suffix> of a level 1 or 2 type
\ takes the type's input below it and executes the value with it, so its caller
\ supplies the hand. Bodies push literals (nested two deep), fetch, store,
\ execute, run runners and helpers, call a helper with the values on top that
\ are its inputs, in either order, PICK2, and QF-Z branches once on its bool. A
\ value whose result is a quotation that takes one (an `if`'s, a helper's) is
\ often run at once; a body may keep one of two values in a cell and join them,
\ or keep one and run it with a hand that does a fact the cell's type does not
\ state for its input. One helper in four takes one input and starts so, its
\ cell stating no facts for the input's hands; QF-Z then starts, half the time,
\ by calling the helper with a literal that keeps or runs what it is handed. One
\ helper in four is a pair helper: unsigned, it takes a quotation of level 1 or
\ 2 and a hand for it, in either order, and starts by handing the one to the
\ other through an apply runner: at once, after keeping the quotation in a cell
\ and running it or its fetch, or keeping the hand, which it returns. QF-H2
\ after a pair QF-H1 two times in three takes QF-H1's inputs, in either order,
\ and starts by calling QF-H1 with them, so the owner is reached on QF-H1's hop.
\ A run prints how often each pair helper was drawn. One declared helper in four
\ is recursive: it takes one or two quotations, each standing on the stack or
\ held in a record, and a count above them, and has two arms, in either order.
\ At count 0 it opens the records and keeps, runs, returns or drops an input;
\ above 0 it calls RECURSE with the count less one or with 0 and with drawn
\ hands, each an input, the other input, a literal or a fetch, and may keep what
\ RECURSE leaves. QF-Z then starts, three times in four, by calling it with a
\ count of 0 to 3 or by keeping a literal that does. Every drawn program is
\ right in its stack shapes and executes only values whose type the checker
\ knows, so a rejection is about facts or a nest's widths.
\
\ A nest is a body's op too, its words declared with the rest: `: QF-W ( a -- [
\ a a -- ] ) drop [: 2drop ;] ;`, `: QF-RUN2 ( a a [ a a -- ] -- ) execute ;`
\ and the width words QF-O<w>, QF-L<w> and QF-N<w>, which give `[ -- w ]`, `[ w
\ -- ]` and `[ [ -- w ] -- ]`, w u8, u16 or cell. It applies QF-W 0 to 3 times
\ to the top, then runs the result with two copies of the top through its own
\ QF-W, by `execute` or QF-RUN2, or joins it with itself; or it pushes two
\ twins, each nested 1 to 4 times, and joins them by QF-PICK2 or runs one with
\ both through the other's QF-W. Twins are two fetches of one level or two width
\ words of one family, so their types differ at most in facts or an integer's
\ width.
\
\ CATCH. A body may catch a literal that keeps the stack's shape, one that leaves
\ a value or one that ends in `1 throw`, or a runner's tick over the top, then
\ drop the code or rethrow it, `dup 0<> if throw then drop`; after `drop` a
\ value a body left is dropped too, run or stored. One RECURSE in three is
\ `[: RECURSE ;] catch` with its code dropped or rethrown.
\
\ LOCALS. One definition in three, a helper or QF-Z, starts `5 {: x:n :}`, and
\ half its literals then start by reading x, `x drop` or `x .`. A literal that
\ reads x, itself or through a literal it makes, is a reader, drawn on as any
\ value is: run, dropped, joined, stored (one store in four through the field
\ of `STRUCTURE qfrec<a> DERIVE addr FIELD v a ;STRUCTURE`), returned, handed
\ to a helper, a runner or RECURSE, or nested. Such a QF-Z takes, half the
\ time, a quotation input above its bool, which its `if` may join with a
\ reader.
\
\ LOOPS. A definition's body may draw a loop, `2 0 do … loop`, `2 0 ?do …
\ loop`, `begin … QF-F @ until` or `begin QF-F @ while … repeat`, over one or
\ two quotations of a cell's shape it pushes first, half of those of level 0 a
\ literal that does drawn facts and may read x. A start may be kept in a cell
\ before the loop. Each pass keeps or runs, in either order, each value it
\ starts on, may drop it for another of its shape, and may keep or run that;
\ after the loop the top value may be kept or run.
\
\ THE MODEL. A quotation value is a literal or an opaque value of a type. An
\ opaque value of `[ ins -- F ]` run with hands does F and requires each hand to
\ fit its input; a literal run does what its body does with the hands it is
\ given. A value fits `[ ins -- F ]` when, run with an opaque hand of each input
\ type, it does no more than F and breaks no rule; an opaque value fits when its
\ type does: no more facts, and each input type fits the other's. A fetch gives
\ an opaque value of the cell's type, as any code may have stored there.
\ QF-PICK2 gives either input, as its type says; QF-W gives its body's
\ `[: 2drop ;]`, so a nest does nothing, but a twin run with both through the
\ other's QF-W must fit the other's type, and twins of unlike width fit only
\ by variance: a narrower width stands for a wider one where the type gives
\ it, a wider for a narrower where the type takes it, the width given in
\ family 0 and taken in families 1 and 2, each QF-W turning that over. Runners and helpers run their bodies where they are called, and
\ an apply runner requires its hand to fit its type's input, then runs the
\ value with it. A quotation type inside a declared input's type counts as
\ kept, so a declared helper, RECURSE, a runner and an apply runner first
\ require each quotation they are handed to fit its declared type but for
\ its outer facts, which only what the body does with it judges. A declared
\ output keeps what the body returns: it must fit the output's type and is
\ then an opaque value of it, but for a literal that reads, which stays
\ itself. A record is the value it holds. A recursive helper's count is data
\ the checker does not know, so a call runs either arm, and RECURSE its body
\ again with the hands it is given, up to three deep, the deepest running
\ only the arm for 0. Every path runs: both arms of the `if` and of a
\ recursive helper, both answers of each QF-PICK2, and each loop one or two
\ passes, `?do` and `while` none too. A program is unsafe when a path stores
\ a value into a cell it does not fit or hands a quotation to an opaque value's
\ input or a declared input it does not fit; a helper is also unsafe when its
\ body is unsafe run alone, with do-nothing inputs of its shapes when unsigned
\ and opaque inputs of its declared types when declared. As the checker judges
\ a body no path runs, each literal is also run alone, with a do-nothing
\ input, and the program is unsafe when that run is.
\ A reader escapes, and the program is unsafe, when a path stores it, hands it
\ to an opaque or do-nothing value's input or to a helper's input the helper
\ may keep, hands RECURSE one this run of the word made (a call of a copy may
\ take it), leaves one this run
\ made past its end, or leaves one after the literal it is made in ran; a
\ helper may keep an input when, run alone with that input a reader, it lets
\ it escape.
\ `catch` runs what it is given as `execute` does. A program is also unsafe,
\ wherever the read stands, when it runs or stores a value a caught body left
\ after dropping the code, or returns the output of a caught RECURSE so, and
\ the body may throw: it calls a defer, a runner or a word that may throw,
\ prints, rethrows, or runs a value not known as a literal that throws nothing
\ (one moved by stack words, an `if` or a word that returns it). A RECURSE
\ throws only what its word throws otherwise.
\
\ PATHS. The model runs one path at a time, each taking the choices of the
\ one before up to the last it turns, its acts numbered as that one's. What
\ follows the end of a body's run depends only on the choices made before
\ the run started, which fix every caller, and on the state it ends in: the
\ stack and EFFECTS. REC-DEPTH, CUR-ACT and PASS end as they started, as each
\ word that sets one puts it back; acts are compared only for equality and
\ each new one is fresh, so ACTS is no part of the state either. Paths that
\ share the choices before a run come one after another, so one that ends
\ the run in a state an earlier one ended it in would repeat that path from
\ there: it stops, and a path takes as many choices as it meets.
\
\ P1: a program the checker accepts is safe, one it rejects E-STALE-READ reads
\ a stale value, and one it rejects E-LOCAL-ESCAPE lets a reader escape,
\ unless it may join a reader with a body's input at a branch's join while
\ BRANCH-JOINS is false, or at a type-variable join (QF-PICK2) while
\ PICK-JOINS is false, and one it rejects E-LOOP-CARRIED has a loop's pass that
\ keeps the value it starts on and carries another, or that keeps or hands on a
\ value that does not fit. P2: a program and its reordered
\ form get one answer: `if A else B then` against `0= if B else A then`;
\ `x y QF-PICK2` against `y x swap QF-PICK2`; two stores of values on the stack
\ made in the other order; a helper's two inputs passed the other way, its body
\ starting with `swap`; `c @ swap` against `>r c @ r>`. P3: a program and its
\ form with every `execute` written as one drawn run the language defines as
\ the same get one answer: `>r r> execute`, `QF-ID execute` after `: QF-ID ;`
\ returns the value, or, when no value the program executes leaves an output
\ and no read may be stale, `catch drop` (on a throw `catch` resets the stack,
\ so a later read of an output is stale, and a caught run throws nothing).
\ When every value a program executes has a cell's shape, a typed form first
\ keeps the value in the cell of the type every value of that shape fits
\ (QF-KB, QF-X0B, QF-YB0B): `QF-EXn` after
\ `: QF-EXn dup QF-<cell> ! execute ;`, that body as a literal run at once, or
\ `['] QF-EXn execute`. The keep checks the value's hand against the cell's
\ input, so a typed form may be rejected where the program is accepted, never
\ the reverse. An unsigned helper that executes its input untouched,
\ `[: execute ;] execute` and a tick of such a helper are not forms: the
\ checker rejects an `execute` of an untyped input (E-EXEC-OPAQUE-XT).
\ P4: a program whose unsigned helpers are each safe run alone, and in which no
\ read may be stale (an inlined body may run a literal its call runs opaque),
\ and its form with every call of an unsigned helper written as that helper's
\ body get one answer, so a helper's record gives a caller what its body gives
\ inline; declared helpers and those that declare x are not inlined, and the
\ form keeps the definitions, since the checker rejects a literal's body that
\ breaks a rule though no path runs it.
\ P5: a program whose QF-H1 is recursive is accepted only where its unrolled form
\ is, as a RECURSE is a call of the finished word. The form defines each recursive
\ helper as three copies, the deepest first, each RECURSE a call of the copy
\ before; the deepest copy's recursive arm drops its inputs and leaves a
\ do-nothing output. Three are enough for two inputs: each hand of the one
\ RECURSE is an input or comes from the body, so a value a call is given stands
\ in one place and then the other within two calls, one the body hands over
\ starts a call later, and every later call is given the same two values as one
\ of the first three. Two are not: a literal handed to one input and moved
\ from there to the input that is kept reaches it in the third. The answer is
\ judged by P1 too.
\ P6: a program of one to three words, each one store through a declared member,
\ is accepted exactly when each stored quotation's facts are among those its
\ place's type states. Its drawer is its own: a place of type `[ -- F ]` is
\ reached through a pointer, a structure's field or member, plain, nested or
\ generic, or a variant's payload; its value is a tick, a literal, a record's
\ member, a helper's result, a local or a fetch; and the store is `!` or a
\ helper's, which an `if` may skip.
\ P7: the model gives a program one answer with and without the pruning PATHS
\ describes, so the state it compares is all a run's end hands on.
\ Each check prints a line naming its case first, so a check that never returns
\ is named by the last line.
\
\ Run: bin/hb --load test/quotation-facts-test.f [-- --count N --seed S]
\ `-- --dump DIR N SEED` writes N programs as DIR/qNNNNN.f, the model's answer
\ in each first line, and runs no property.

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

package QUOTATION-FACTS-TEST
private

1 constant RENDERS
2 constant PARSES

\ A type of a typed cell: its level (0 `[ -- F ]` to 2), then two bits of
\ facts per level from bit 2, the outermost first.
: TY-LEVEL ( n -- n ) 3 and ;
: TY-FACTS ( n -- n ) 2 rshift 3 and ;
: TY-IN ( n -- n ) dup 3 and 1-  swap 4 rshift 2 lshift or ;

: DRAW-TYPE ( n -- n ) {: lvl:n :}
   lvl  lvl 1+ 0 ?do 4 PROP:RND% i 1 lshift 2 + lshift or loop ;

\ The text of the program and of the model's reason, in one buffer.
16384 constant TEXT-CAP
TEXT-CAP BUFFER: TEXT
variable TEXT-N
TYPED-VARIABLE LINES bool        \ definitions end in a line feed

: T+ ( str -- ) {: s:str :}
   TEXT-N @ s STR:LEN + TEXT-CAP > if E-STR-CAPACITY throw then
   s STR:DATA TEXT TEXT-N @ + s STR:LEN BYTE-COPY
   s STR:LEN TEXT-N +! ;

: TC+ ( n -- ) {: c:n :}
   TEXT-N @ 1+ TEXT-CAP > if E-STR-CAPACITY throw then
   c >U8 TEXT TEXT-N @ + c!  1 TEXT-N +! ;

: N+ ( n -- ) FMT:INT$ T+ ;
: TEXT$ ( -- str ) TEXT TEXT-N @ >str ;
: SEP+ ( -- ) LINES @ if 10 TC+ else s"   " T+ then ;

: LEVEL-CHAR ( n -- n ) s" KXY" STR:DATA + c@ ;
: FACT-CHAR ( n -- n ) s" 0RPB" STR:DATA + c@ ;

: SUFFIX+ ( n -- ) {: t:n :}
   t TY-LEVEL LEVEL-CHAR TC+
   t TY-LEVEL 1+ 0 ?do
      t  t TY-LEVEL i - 1 lshift 2 + rshift 3 and FACT-CHAR TC+
   loop ;

: CELL-NAME+ ( n -- ) s" QF-" T+ SUFFIX+ ;
: RUNNER-NAME+ ( n -- ) s" QF-RUN-" T+ SUFFIX+ ;
: APPLY-NAME+ ( n -- ) s" QF-AP-" T+ SUFFIX+ ;

: FACTS+ ( n -- ) {: f:n :}
   f RENDERS and 0<> if s"  renders" T+ then
   f PARSES and 0<> if s"  parses" T+ then ;

: TYPE+ ( n -- ) {: t:n :}
   s" [ " T+
   t TY-LEVEL 0 > if t TY-IN RECURSE s"  " T+ then
   s" --" T+  t TY-FACTS FACTS+  s"  ]" T+ ;

\ A value's type without facts, [ in -- out ] with at most one of each, interned per program; shapes 0 to 2
\ are those of cell levels 0 to 2.
256 constant SHAPES-CAP
SHAPES-CAP TYPED-BUFFER SH-NIN n
SHAPES-CAP TYPED-BUFFER SH-IN n
SHAPES-CAP TYPED-BUFFER SH-NOUT n
SHAPES-CAP TYPED-BUFFER SH-OUT n
variable SHAPES-N

: SAME-SHAPE? ( n n n n n -- bool ) {: s:n nin:n in:n nout:n out:n :}
   s SH-NIN @ nin =  s SH-IN @ in = and
   s SH-NOUT @ nout = and  s SH-OUT @ out = and ;

\ nin 0 takes in -1 and nout 0 takes out -1.
: SHAPE ( n n n n -- n ) {: nin:n in:n nout:n out:n :}
   SHAPES-N @ 0 ?do
      i nin in nout out SAME-SHAPE? if i unloop exit then
   loop
   SHAPES-N @ {: s:n :}
   s SHAPES-CAP >= if E-STR-CAPACITY throw then
   nin s SH-NIN !  in s SH-IN !  nout s SH-NOUT !  out s SH-OUT !
   s 1+ SHAPES-N !  s ;

: SHAPES-RESET ( -- )
   0 SHAPES-N !
   0 -1 0 -1 SHAPE drop  1 0 0 -1 SHAPE drop  1 1 0 -1 SHAPE drop ;

\ A shape's cell level, -1 when no cell has it.
: CELL-LEVEL ( n -- n ) dup 3 < if exit then drop -1 ;
: CELL-SHAPE? ( n -- bool ) CELL-LEVEL 0< 0= ;

: SH-DEPTH ( n -- n ) {: s:n :}
   s 0< if 0 exit then
   s SH-IN @ RECURSE  s SH-OUT @ RECURSE  max 1+ ;

\ Ops linked into bodies, a literal's, an arm's, a helper's or QF-Z's; bodies 0 to 3 are the literals
\ runners hand, doing the facts of their number.
0 constant K-LIT       \ a: body
1 constant K-DUP
2 constant K-SWAP
3 constant K-DROP
4 constant K-OVER
5 constant K-STORE     \ a: cell type
6 constant K-FETCH     \ a: cell type
7 constant K-EXEC      \ a: shape run
8 constant K-RUN       \ a: runner's input type
9 constant K-PICK
10 constant K-CALL     \ a: helper; c: the count a recursive one takes
11 constant K-IF       \ a, b: arm bodies; c: values above the bool
12 constant K-RW
13 constant K-RP
14 constant K-PAIR     \ a, b: bodies that push x and y for QF-PICK2
15 constant K-DUP2     \ a, b: cells the top is stored in, in turn
16 constant K-STORE2   \ a: cell for the top, b: for the one below
17 constant K-BDROP    \ drops QF-Z's bool
18 constant K-UNDER    \ a: cell type fetched under the top; b: via the return stack
19 constant K-APPLY    \ a: cell type of the top, run with the value below
20 constant K-ZERO     \ a, b: bodies at count 0 and above; c: the recursive helper
21 constant K-RECUR    \ a: the helper
22 constant K-BOX      \ a: values above the one put in a record
23 constant K-UNBOX    \ a: values above the one taken out
24 constant K-NEST     \ a: its tail (NT-); b: QF-W's count; c: the twins (TWINS-OF)
25 constant K-READ     \ a: 0 reads the local x with `x drop`, 1 with `x .`
26 constant K-CATCH    \ a: the caught body, or a runner's type; b: what follows (CF-); c: what is caught (CK-)
27 constant K-LOOP     \ a: a pass's body; b: its form (LOOP+) plus 4 times the values it carries

0 constant CK-KEEP     \ a literal that keeps the stack's shape
1 constant CK-RESHAPE  \ one that leaves a value
2 constant CK-THROW    \ one that ends in `1 throw`
3 constant CK-RUNNER   \ a runner's tick, over the top
0 constant CF-DROP     \ `drop`, then a reshaping body's output dropped too
1 constant CF-RETHROW  \ `dup 0<> if throw then drop`
2 constant CF-EXEC     \ `drop`, then the output executed
3 constant CF-STORE    \ `drop`, then the output stored in the cell of type b 2 rshift

4096 constant OPS-CAP
240 constant OPS-BUDGET
OPS-CAP TYPED-BUFFER OP-KIND n
OPS-CAP TYPED-BUFFER OP-A n
OPS-CAP TYPED-BUFFER OP-B n
OPS-CAP TYPED-BUFFER OP-C n
OPS-CAP TYPED-BUFFER OP-NEXT n
OPS-CAP TYPED-BUFFER OP-FLIP bool
variable OPS-N
variable DRAWN-OPS                \ the first op after those of bodies 0 to 3

1024 constant BODIES-CAP
BODIES-CAP TYPED-BUFFER BODY-HEAD n
BODIES-CAP TYPED-BUFFER BODY-TAIL n
BODIES-CAP TYPED-BUFFER B-LIT bool      \ a literal's body
BODIES-CAP TYPED-BUFFER B-READS bool    \ a literal that reads a local, itself or through one it makes
BODIES-CAP TYPED-BUFFER B-ENCL n        \ the literal a body is written in, -1 none
BODIES-CAP TYPED-BUFFER B-NIN n
BODIES-CAP TYPED-BUFFER B-IN n          \ its input's shape
variable BODIES-N
variable CUR-BODY
variable CUR-LIT                  \ the literal being drawn, -1 none

: BODY-NEW ( -- n )
   BODIES-N @ {: b:n :}
   b BODIES-CAP >= if E-STR-CAPACITY throw then
   -1 b BODY-HEAD !  -1 b BODY-TAIL !
   false b B-LIT !  false b B-READS !  CUR-LIT @ b B-ENCL !  0 b B-NIN !
   b 1+ BODIES-N !  b ;

: LINK ( n -- ) {: op:n :}
   CUR-BODY @ {: b:n :}
   b BODY-TAIL @ dup 0< if drop op b BODY-HEAD ! else op swap OP-NEXT ! then
   op b BODY-TAIL ! ;

: OP+ ( n n n -- ) {: kind:n a:n b:n :}
   OPS-N @ {: op:n :}
   op OPS-CAP >= if E-STR-CAPACITY throw then
   kind op OP-KIND !  a op OP-A !  b op OP-B !  0 op OP-C !
   -1 op OP-NEXT !  false op OP-FLIP !
   op 1+ OPS-N !  op LINK ;

: OP0+ ( n -- ) 0 0 OP+ ;

\ Draws whether the variant renders the last op reordered.
: FLIP+ ( -- ) 2 PROP:RND% 0<> OPS-N @ 1- OP-FLIP ! ;

: AST-RESET ( -- )
   0 OPS-N !  0 BODIES-N !  -1 CUR-LIT !  SHAPES-RESET
   4 0 ?do
      BODY-NEW CUR-BODY !
      i RENDERS and 0<> if K-RW OP0+ then
      i PARSES and 0<> if K-RP OP0+ then
   loop  OPS-N @ DRAWN-OPS ! ;

\ Whether a QF-PICK2 segment pushes a literal that reads a local.
: SEG-READS ( n -- bool )
   BODY-HEAD @ {: op:n :}
   op OP-KIND @ K-LIT = if op OP-A @ B-READS @ else false then ;

: OP-READS ( n -- bool ) {: op:n :}
   op OP-KIND @ {: k:n :}
   k K-READ = if true exit then
   k K-LIT = if op OP-A @ B-READS @ exit then
   k K-PAIR = if op OP-A @ SEG-READS  op OP-B @ SEG-READS  or exit then
   k K-CATCH = if op OP-C @ CK-RUNNER <> if op OP-A @ B-READS @ exit then then
   false ;

\ Whether body b reads a local: a read, a literal that reads, or a segment
\ that pushes one.
: BODY-READS ( n -- bool )
   BODY-HEAD @ begin dup 0< 0= while
      dup OP-READS if drop true exit then
      OP-NEXT @
   repeat drop false ;

\ Helpers. An unsigned helper's inputs and output are shapes, a declared
\ one's are types; -1 is no output.
2 constant HELPERS-CAP
HELPERS-CAP TYPED-BUFFER H-DECL bool
HELPERS-CAP TYPED-BUFFER H-NIN n
HELPERS-CAP TYPED-BUFFER H-IN0 n
HELPERS-CAP TYPED-BUFFER H-IN1 n
HELPERS-CAP TYPED-BUFFER H-OUT n
HELPERS-CAP TYPED-BUFFER H-BODY n
HELPERS-CAP TYPED-BUFFER H-FLIP bool
HELPERS-CAP TYPED-BUFFER H-OUT-KNOWN bool
HELPERS-CAP TYPED-BUFFER H-OUT-FROM n   \ bit i: the output is input i
HELPERS-CAP TYPED-BUFFER H-OUT-PICK bool \ a QF-PICK2 in the body joined what the output is
HELPERS-CAP TYPED-BUFFER H-PIN n        \ bit i: the body typed input i
HELPERS-CAP TYPED-BUFFER H-KR bool       \ the body first keeps its input and runs it
HELPERS-CAP TYPED-BUFFER H-PAIR n        \ how the body first hands one input to the other
HELPERS-CAP TYPED-BUFFER H-REC bool      \ recursive: a count stands above the inputs
HELPERS-CAP TYPED-BUFFER H-BOX n         \ bit i: input i is in a record
HELPERS-CAP TYPED-BUFFER H-ONCE bool     \ RECURSE takes 0, not the count less one
HELPERS-CAP TYPED-BUFFER H-LATE bool     \ the arm for count 0 is the second
HELPERS-CAP TYPED-BUFFER H-LOCALS bool   \ the body declares the local x, which its literals may read
HELPERS-CAP TYPED-BUFFER H-KEEPS n       \ bit i: the model finds that the helper may keep input i
HELPERS-CAP TYPED-BUFFER H-PASS n        \ the input the body returns, moved by stack words only, else -1
variable HELPERS-N
3 constant MOST-COUNT             \ the largest count a call gives
variable PROGRAMS                 \ programs drawn in this run
variable CALLABLE-N               \ helpers the body being drawn may call
TYPED-VARIABLE Z-BOOL bool
TYPED-VARIABLE REC-FIRST bool     \ QF-H1 is drawn, recursive
TYPED-VARIABLE BOOL-LIVE bool     \ QF-Z's bool waits under its values
variable Z-BODY
TYPED-VARIABLE Z-LOCALS bool      \ QF-Z declares the local x
variable Z-IN                     \ the type of QF-Z's quotation input, -1 none
TYPED-VARIABLE LOCALS-ON bool     \ the definition being drawn declares x
TYPED-VARIABLE NEXT-LIT bool      \ the next body drawn is a literal's
TYPED-VARIABLE JOIN-INPUT bool    \ a reader may be joined with a body's input at a branch's join
TYPED-VARIABLE PICK-INPUT bool    \ a reader may be joined with a body's input at QF-PICK2
TYPED-VARIABLE LOOP-DRAWN bool    \ the program has a loop
TYPED-VARIABLE PASS-KEEPS bool    \ a loop's pass keeps the value it starts on, then carries another

: AS-SHAPE ( n n -- n ) {: h:n x:n :}
   x 0< if -1 exit then
   h H-DECL @ if x TY-LEVEL else x then ;

: IN-SHAPE ( n n -- n ) {: h:n at:n :}
   h  at 0= if h H-IN0 @ else h H-IN1 @ then  AS-SHAPE ;

\ The shape and type variable of each value on the drawn body's stack: the checker executes a value only
\ when its type is known there.
512 constant VARS-CAP
VARS-CAP TYPED-BUFFER VAR-UP n
VARS-CAP TYPED-BUFFER VAR-KNOWN bool
VARS-CAP TYPED-BUFFER VAR-READ bool    \ it may be a literal that reads a local
VARS-CAP TYPED-BUFFER VAR-INPUT bool   \ it may be a body's input
VARS-CAP TYPED-BUFFER VAR-PICK bool    \ a QF-PICK2 joined it
variable VARS-N

: VAR-NEW ( bool -- n ) {: known:bool :}
   VARS-N @ {: v:n :}
   v VARS-CAP >= if E-STR-CAPACITY throw then
   v v VAR-UP !  known v VAR-KNOWN !  false v VAR-READ !  false v VAR-INPUT !  false v VAR-PICK !
   v 1+ VARS-N !  v ;

: ROOT ( n -- n ) begin dup VAR-UP @ 2dup <> while nip repeat drop ;
: KNOWN? ( n -- bool ) ROOT VAR-KNOWN @ ;
: PIN ( n -- ) true swap ROOT VAR-KNOWN ! ;

: READ! ( n -- ) ROOT true swap VAR-READ ! ;
: INPUT! ( n -- ) ROOT true swap VAR-INPUT ! ;

\ A join of a reader with an input sets PICK-INPUT where pick, a QF-PICK2's, else JOIN-INPUT.
: UNION ( n n bool -- n ) {: pick:bool :} ROOT swap ROOT {: b:n a:n :}
   a b = if a exit then
   a VAR-READ @ b VAR-INPUT @ and  a VAR-INPUT @ b VAR-READ @ and  or
   if  pick if true PICK-INPUT ! else true JOIN-INPUT ! then  then
   a b VAR-UP !
   a VAR-KNOWN @ b VAR-KNOWN @ or a VAR-KNOWN !
   a VAR-READ @ b VAR-READ @ or a VAR-READ !
   a VAR-INPUT @ b VAR-INPUT @ or a VAR-INPUT !
   a VAR-PICK @ b VAR-PICK @ or pick or a VAR-PICK !  a ;

\ Bit 0 VAR-READ, bit 1 VAR-INPUT, which FLOW gives another value.
: FLAGS-OF ( n -- n ) ROOT {: r:n :}
   r VAR-READ @ if 1 else 0 then  r VAR-INPUT @ if 2 else 0 then  or ;

: FLOW ( n n -- ) {: f:n v:n :}
   f 1 and 0<> if v READ! then  f 2 and 0<> if v INPUT! then ;

-1 constant UNKNOWN-VAR           \ GEN-BODY's input: a fresh unknown type
-2 constant KNOWN-VAR             \ a fresh known one

: IN-VAR ( n -- n ) dup 0< if KNOWN-VAR = VAR-NEW  dup INPUT! then ;

64 constant GS-CAP
GS-CAP TYPED-BUFFER GS n
GS-CAP TYPED-BUFFER GV n
GS-CAP TYPED-BUFFER GT bool          \ running it may throw, as the checker knows the value
GS-CAP TYPED-BUFFER GO n             \ the helper input it is, moved by stack words only, else -1
variable GS-N
variable GS-BASE

: GS-DEPTH ( -- n ) GS-N @ GS-BASE @ - ;

: GS-PUSH ( n n -- ) {: s:n v:n :}
   GS-N @ GS-CAP >= if E-STR-CAPACITY throw then
   s GS-N @ GS !  v GS-N @ GV !  true GS-N @ GT !  -1 GS-N @ GO !  1 GS-N +! ;

: GS-POP ( -- n ) -1 GS-N +!  GS-N @ GS @ ;
: GS-AT ( n -- n ) GS-N @ 1- swap - ;
: GS-PICK ( n -- n ) GS-AT GS @ ;
: GV-PICK ( n -- n ) GS-AT GV @ ;
: GT-PICK ( n -- bool ) GS-AT GT @ ;
: GO-PICK ( n -- n ) GS-AT GO @ ;
: TOP-THROWS! ( bool -- ) 0 GS-AT GT ! ;
: TOP-ORIGIN! ( n -- ) 0 GS-AT GO ! ;
: GS-COPY ( n -- ) {: k:n :}
   k GS-PICK k GV-PICK GS-PUSH  k 1+ GT-PICK TOP-THROWS!  k 1+ GO-PICK TOP-ORIGIN! ;
: PUSH-KNOWN ( n -- ) true VAR-NEW GS-PUSH ;
: TOP-KNOWN? ( -- bool ) 0 GV-PICK KNOWN? ;

: SLOT-SWAP ( n n -- ) {: a:n b:n :}
   a GS @ b GS @ a GS ! b GS !  a GV @ b GV @ a GV ! b GV !
   a GT @ b GT @ a GT ! b GT !  a GO @ b GO @ a GO ! b GO ! ;

: GS-SWAP ( -- ) 0 GS-AT 1 GS-AT SLOT-SWAP ;

-2 constant FREE                  \ a body's output: whatever it keeps
-1 constant NONE
3 constant MOST-LEVEL             \ a body this deep draws no ops of its own
variable LAST-NOUT
variable LAST-OUT
variable LAST-VAR
TYPED-VARIABLE LAST-THROWS bool
variable LAST-ORIGIN
TYPED-VARIABLE IN-THROWS bool     \ GEN-BODY's input may throw when run: false for an arm's value that throws nothing
TYPED-VARIABLE IN-ORIGINS bool    \ GEN-BODY's inputs are a helper's, each its own origin

\ ( body -- bool ) whether running the body may throw.
defer BODY-THROWS? ( n -- bool )

\ ( nin in0 in1 var0 var1 output level -- body )
defer GEN-BODY ( n n n n n n n -- n )

\ Pushes literal b, of shape s.
: LIT-PUSHED ( n n -- ) {: b:n s:n :}
   K-LIT b 0 OP+  s PUSH-KNOWN  b B-READS @ if 0 GV-PICK READ! then
   b BODY-THROWS? TOP-THROWS! ;

: PUSH-LIT ( n n -- ) {: s:n lvl:n :}
   s SH-NIN @  s SH-IN @  -1  UNKNOWN-VAR UNKNOWN-VAR
   s SH-NOUT @ 0 > if s SH-OUT @ else NONE then
   lvl 1+  true NEXT-LIT !  GEN-BODY  s LIT-PUSHED ;

: FETCH-OF ( n -- ) {: lvl:n :}
   K-FETCH lvl DRAW-TYPE 0 OP+  lvl PUSH-KNOWN ;

\ A value of shape s: a fetch or a literal.
: PUSH-SHAPE ( n n -- ) {: s:n lvl:n :}
   s CELL-SHAPE? if
      lvl 1+ MOST-LEVEL >=  2 PROP:RND% 0<> or if s FETCH-OF exit then
   then
   s lvl PUSH-LIT ;

: DROP-TOP ( -- ) K-DROP OP0+  GS-POP drop ;

\ In a definition that declares x, one store in four goes through a record's field.
: G-STORE ( -- )
   0 GV-PICK PIN
   K-STORE  0 GS-PICK CELL-LEVEL DRAW-TYPE  0 OP+  GS-POP drop
   LOCALS-ON @ if 4 PROP:RND% 0= if 1 OPS-N @ 1- OP-C ! then then ;

: G-RUNNER ( -- )
   0 GV-PICK PIN
   K-RUN  0 GS-PICK DRAW-TYPE  0 OP+  GS-POP drop ;

\ An output may be what the value or its hand, of flags f, was.
: EXEC-OUT ( n n -- ) {: s:n f:n :}
   s SH-NOUT @ 0 > if s SH-OUT @ PUSH-KNOWN  f 0 GV-PICK FLOW then ;

\ Executes the top, of shape s; c: whether it may throw, which the checker knows from the
\ literal a value is, moved by stack words, `>r r>` or a word that returns it.
: EXEC-OP+ ( n -- ) K-EXEC swap 0 OP+  0 GT-PICK if 1 else 0 then OPS-N @ 1- OP-C ! ;

\ Executes the known top, handing it a fresh value when it takes one.
: EXEC-FRESH ( n -- ) {: lvl:n :}
   0 GS-PICK {: s:n :}
   s SH-NIN @ 0 > if s SH-IN @ lvl PUSH-SHAPE  K-SWAP OP0+  GS-SWAP then
   0 GV-PICK FLAGS-OF  s SH-NIN @ 0 > if 1 GV-PICK FLAGS-OF or then {: f:n :}
   s EXEC-OP+  GS-POP drop
   s SH-NIN @ 0 > if GS-POP drop then
   s f EXEC-OUT ;

: HAND-BELOW? ( n -- bool ) {: s:n :}
   s SH-NIN @ 0 >  GS-DEPTH 2 >= and if 1 GS-PICK s SH-IN @ = else false then ;

: APPLY-OK? ( -- bool )
   GS-DEPTH 0= if false exit then
   0 GS-PICK CELL-LEVEL 0 >  0 GS-PICK HAND-BELOW? and ;

: G-APPLY ( n -- ) {: t:n :}
   0 GV-PICK PIN  1 GV-PICK PIN
   K-APPLY t 0 OP+  GS-POP drop  GS-POP drop ;

: EXEC-BELOW ( n -- ) {: s:n :}
   1 GV-PICK PIN  0 GV-PICK FLAGS-OF 1 GV-PICK FLAGS-OF or {: f:n :}
   s EXEC-OP+  GS-POP drop  GS-POP drop  s f EXEC-OUT ;

\ Executes the top, handing it the value below when that has its input; an
\ unknown top is stored first.
: G-EXEC ( n -- ) {: lvl:n :}
   0 GS-PICK {: s:n :}
   TOP-KNOWN? 0= if
      s CELL-SHAPE? 0= if DROP-TOP exit then
      K-DUP OP0+  0 GS-COPY  G-STORE
   then
   s HAND-BELOW? if s EXEC-BELOW exit then
   lvl EXEC-FRESH ;

\ Ends the top value without pushing another.
: CONSUME-TOP ( n -- ) {: lvl:n :}
   0 GS-PICK {: s:n :}
   lvl MOST-LEVEL >= if DROP-TOP exit then
   4 PROP:RND% {: k:n :}
   k 1 = s CELL-SHAPE? and if G-STORE exit then
   k 2 = s 2 < and if G-RUNNER exit then
   k 3 = s SH-NOUT @ 0= and TOP-KNOWN? and if lvl EXEC-FRESH exit then
   DROP-TOP ;

: CONSUME-ALL ( n -- ) {: lvl:n :}
   begin GS-DEPTH 0 > while lvl CONSUME-TOP repeat ;

: KEPT ( n n n -- )
   LAST-VAR !  LAST-OUT !  dup LAST-NOUT !
   0 > if 0 GT-PICK 0 GO-PICK else true -1 then  LAST-ORIGIN !  LAST-THROWS ! ;

: KEEP-TOP ( n -- ) {: lvl:n :}
   begin GS-DEPTH 1 > while K-SWAP OP0+ GS-SWAP lvl CONSUME-TOP repeat
   1  0 GS-PICK  0 GV-PICK KEPT ;

: KEEP? ( -- bool )
   GS-DEPTH 0= if false exit then
   0 GS-PICK SH-DEPTH 2 <=  2 PROP:RND% 0<> and ;

: CLOSE ( n n -- ) {: out:n lvl:n :}
   out FREE = if
      KEEP? if lvl KEEP-TOP exit then
      lvl CONSUME-ALL  0 -1 -1 KEPT exit
   then
   out 0< if lvl CONSUME-ALL  0 -1 -1 KEPT exit then
   GS-DEPTH 0 > if
      0 GS-PICK out =  2 PROP:RND% 0<> and if lvl KEEP-TOP exit then
   then
   lvl CONSUME-ALL
   out lvl PUSH-SHAPE  1 out 0 GV-PICK KEPT ;

: G-FETCH ( -- ) 3 PROP:RND% FETCH-OF ;

: IN-DRAW ( -- n )
   3 PROP:RND% {: k:n :}
   k 2 < if k exit then
   GS-DEPTH 0= if 0 exit then
   0 GS-PICK SH-DEPTH 2 <= if 0 GS-PICK else 0 then ;

: G-LIT ( n -- ) {: lvl:n :}
   2 PROP:RND% {: nin:n :}
   nin 0 > if IN-DRAW else -1 then {: in:n :}
   nin in -1 UNKNOWN-VAR UNKNOWN-VAR FREE lvl 1+  true NEXT-LIT !  GEN-BODY
   nin in LAST-NOUT @ LAST-OUT @ SHAPE LIT-PUSHED ;

: G-PUSH ( n -- ) {: lvl:n :}
   lvl 2 < if lvl G-LIT else G-FETCH then ;

\ A literal of a cell's shape stored in a cell that states facts.
: G-LIT-STORE ( n -- ) {: lvl:n :}
   3 PROP:RND% {: l:n :}
   l lvl PUSH-LIT
   l DRAW-TYPE {: t:n :}
   K-STORE  t TY-FACTS 0= if t 4 or else t then  0 OP+  GS-POP drop ;

\ A body that pushes one value of shape s, for QF-PICK2's reordering.
: SEG-BODY ( n n -- n ) {: s:n lvl:n :}
   CUR-BODY @ {: outer:n :}
   BODY-NEW {: b:n :}
   b CUR-BODY !  s lvl PUSH-SHAPE  GS-POP drop
   outer CUR-BODY !  b ;

: PAIR-SHAPE ( -- n )
   3 PROP:RND% {: k:n :}
   k 2 < if k exit then
   GS-DEPTH 0= if 1 exit then
   0 GS-PICK SH-DEPTH 2 <= if 0 GS-PICK else 1 then ;

: G-PAIR ( n -- ) {: lvl:n :}
   PAIR-SHAPE {: s:n :}
   s lvl SEG-BODY  s lvl SEG-BODY {: x:n y:n :}
   K-PAIR x y OP+ FLIP+  s PUSH-KNOWN
   x SEG-READS y SEG-READS or if 0 GV-PICK READ! then
   x BODY-HEAD @ {: op:n :}
   op OP-KIND @ K-LIT = if op OP-A @ BODY-THROWS? TOP-THROWS! then ;

: G-PICK ( n -- ) {: lvl:n :}
   GS-DEPTH 2 >= if
      0 GS-PICK 1 GS-PICK = if
         K-PICK OP0+  0 GS-PICK  0 GV-PICK 1 GV-PICK true UNION {: s:n v:n :}
         1 GT-PICK 1 GO-PICK {: t:bool o:n :}   \ QF-PICK2 returns the lower
         GS-POP drop GS-POP drop  s v GS-PUSH  t TOP-THROWS!  o TOP-ORIGIN! exit
      then
   then
   lvl G-PAIR ;

: G-STORE-TWO ( n -- ) {: lvl:n :}
   0 GS-PICK CELL-LEVEL {: top:n :}
   top 0< if lvl G-PUSH exit then
   GS-DEPTH 2 >= if 1 GS-PICK CELL-LEVEL else -1 then {: under:n :}
   0 GV-PICK PIN
   under 0< 0=  2 PROP:RND% 0<> and if
      1 GV-PICK PIN
      K-STORE2 top DRAW-TYPE under DRAW-TYPE OP+ FLIP+
      GS-POP drop GS-POP drop exit
   then
   K-DUP2 top DRAW-TYPE top DRAW-TYPE OP+ FLIP+  GS-POP drop ;

: ARGS-ON-TOP? ( n -- bool ) {: h:n :}
   h H-NIN @ {: nin:n :}
   GS-DEPTH nin < if false exit then
   nin 0= if true exit then
   nin 1 = if 0 GS-PICK h 0 IN-SHAPE = exit then
   1 GS-PICK h 0 IN-SHAPE =  0 GS-PICK h 1 IN-SHAPE = and ;

\ The variable of argument at of helper h, whose inputs are on top.
: ARG-VAR ( n n -- n ) {: h:n at:n :} h H-NIN @ 1- at - GV-PICK ;

\ What a call of h leaves: a declared output is known; an unsigned one is
\ known when its body knew it, and is the arguments it came from.
: CALL-VAR ( n -- n ) {: h:n :}
   h H-DECL @ if true VAR-NEW exit then
   h H-OUT-KNOWN @ VAR-NEW
   h H-NIN @ 0 ?do
      h H-OUT-FROM @ 1 i lshift and 0<> if h i ARG-VAR h H-OUT-PICK @ UNION then
   loop ;

: PIN-ARGS ( n -- ) {: h:n :}
   h H-NIN @ 0 ?do
      h H-DECL @  h H-PIN @ 1 i lshift and 0<>  or if h i ARG-VAR PIN then
   loop ;

: ARGS-SWAPPED? ( n -- bool ) {: h:n :}
   h H-NIN @ 2 <>  GS-DEPTH 2 < or if false exit then
   0 GS-PICK h 0 IN-SHAPE =  1 GS-PICK h 1 IN-SHAPE = and ;

: CALL-OF ( n n -- ) {: h:n lvl:n :}
   h ARGS-ON-TOP? 0= if
      h ARGS-SWAPPED? if K-SWAP OP0+ GS-SWAP else
         h H-NIN @ 0 ?do h i IN-SHAPE lvl PUSH-SHAPE loop
      then
   then
   K-CALL h 0 OP+
   h H-REC @ if MOST-COUNT 1+ PROP:RND% OPS-N @ 1- OP-C ! then
   h PIN-ARGS  h CALL-VAR {: v:n :}
   0  h H-NIN @ 0 ?do i GV-PICK FLAGS-OF or loop {: f:n :}
   h H-PASS @ {: pass:n :}
   pass 0< if true -1 else h H-NIN @ 1- pass - dup GT-PICK swap GO-PICK then {: t:bool o:n :}
   h H-NIN @ 0 ?do GS-POP drop loop
   h h H-OUT @ AS-SHAPE {: out:n :}
   out 0< if exit then
   out v GS-PUSH  t TOP-THROWS!  o TOP-ORIGIN!  h H-DECL @ if f v FLOW then
   out SH-NIN @ 0 >  2 PROP:RND% 0<> and if lvl G-EXEC then ;

: G-CALL ( n -- ) {: lvl:n :}
   CALLABLE-N @ 0= if lvl G-PUSH exit then
   CALLABLE-N @ PROP:RND% lvl CALL-OF ;

\ Keeps the second value in a cell and joins it with the top: `over`, a
\ store, `swap`, QF-PICK2.
: G-KEEP-JOIN ( n -- ) {: lvl:n :}
   GS-DEPTH 2 < if lvl G-PUSH exit then
   0 GS-PICK 1 GS-PICK <>  0 GS-PICK CELL-SHAPE? 0= or if lvl G-PUSH exit then
   K-OVER OP0+  1 GS-COPY  G-STORE  K-SWAP OP0+  GS-SWAP  lvl G-PICK ;

\ For shape s, a cell type whose input states none of the facts c and a hand
\ type that does the facts g.
: KEEP-TYPES ( n n n -- n n ) {: s:n c:n g:n :}
   s DRAW-TYPE {: t0:n :}
   t0  t0 TY-IN TY-FACTS c and 4 lshift xor
   s 1- DRAW-TYPE {: h0:n :}
   h0  h0 TY-FACTS g xor 2 lshift xor ;

\ Keeps the top in a cell of type t, then runs it with a fetched hand of type h.
: KEEP-RUN ( n n -- ) {: t:n h:n :}
   0 GS-PICK {: s:n :}
   K-DUP OP0+  0 GS-COPY  0 GV-PICK PIN  K-STORE t 0 OP+  GS-POP drop
   K-UNDER h 2 PROP:RND% OP+ FLIP+  s 1- PUSH-KNOWN  GS-SWAP
   s EXEC-OP+  GS-POP drop  GS-POP drop ;

\ The hand does a fact the cell's type does not state for its input.
: G-KEEP-RUN ( n -- ) {: lvl:n :}
   0 GS-PICK {: s:n :}
   s CELL-LEVEL 1 < if lvl G-PUSH exit then
   3 PROP:RND% 1+ {: g:n :}
   s g g KEEP-TYPES KEEP-RUN ;

\ A quotation that takes a value and leaves one, both drawn.
: RUN-SHAPE ( -- n ) 1 IN-DRAW 1 3 PROP:RND% SHAPE ;

\ QF-Z's `if`: each arm takes the top m values and leaves the same shapes, the first's or a drawn
\ quotation that takes a value, which the join may run at once.
: G-IF ( n -- ) {: lvl:n :}
   GS-DEPTH {: above:n :}
   false BOOL-LIVE !
   above 0 > if 2 PROP:RND% else 0 then {: m:n :}
   m 0 > if 0 GS-PICK 0 GV-PICK 0 GT-PICK GS-POP drop else -1 -1 true then {: in:n v:n vt:bool :}
   2 PROP:RND% 0<> if RUN-SHAPE else FREE then {: first:n :}
   vt IN-THROWS !  m in -1 v -1 first lvl GEN-BODY {: a:n :}
   LAST-NOUT @ 0 > if LAST-OUT @ else NONE then  LAST-VAR @ LAST-THROWS @ {: out:n va:n ta:bool :}
   vt IN-THROWS !  m in -1 v -1 out lvl GEN-BODY {: b:n :}
   K-IF a b OP+ FLIP+  above OPS-N @ 1- OP-C !
   out 0< if exit then
   out  va LAST-VAR @ false UNION  GS-PUSH  ta LAST-THROWS @ or TOP-THROWS!
   out SH-NIN @ 0 >  2 PROP:RND% 0<> and 0= if exit then
   lvl G-EXEC
   GS-DEPTH 0= if exit then
   0 GS-PICK out SH-OUT @ =  out SH-NOUT @ 0 > and  out SH-OUT @ CELL-SHAPE? and
   if G-STORE then ;

: IF-OK? ( n -- bool ) {: lvl:n :}
   BOOL-LIVE @  lvl 0= and  GS-DEPTH 3 < and ;

: G-RUN ( n -- ) {: lvl:n :}
   APPLY-OK? if 2 PROP:RND% 0<> if 0 GS-PICK DRAW-TYPE G-APPLY exit then then
   0 GS-PICK 2 < if G-RUNNER else lvl G-EXEC then ;

: G-ON-STACK ( n n -- ) {: k:n lvl:n :}
   k case
      2 of G-STORE endof
      3 of lvl G-EXEC endof
      4 of K-DUP OP0+  0 GS-COPY endof
      5 of GS-DEPTH 2 >= if K-SWAP OP0+ GS-SWAP else lvl G-PUSH then endof
      6 of DROP-TOP endof
      7 of GS-DEPTH 2 >= if K-OVER OP0+ 1 GS-COPY else lvl G-PUSH then endof
      8 of lvl G-RUN endof
      9 of lvl G-PICK endof
      lvl G-STORE-TWO
   endcase ;

\ A nest's tail: two twins nested alike are joined by QF-PICK2 or run, one
\ through the other's QF-W; a nest of the top is run through its own QF-W or
\ joined with itself.
0 constant NT-PICK        \ x y QF-PICK2 drop
1 constant NT-BACK        \ x dup y QF-PICK2 swap QF-PICK2 drop
2 constant NT-OVER        \ x dup y QF-PICK2 over QF-PICK2 2drop
3 constant NT-RUN2        \ x y over QF-W QF-RUN2
4 constant NT-EXEC        \ x y over QF-W execute
5 constant NT-ONE-EXEC    \ v dup dup QF-W execute
6 constant NT-ONE-RUN2    \ v dup dup QF-W QF-RUN2
7 constant NT-ONE-PICK    \ v dup QF-PICK2 drop
3 constant FETCHED        \ the twins' family when they are fetches

\ The twins: family 0 to 2, a word giving `[ -- w ]`, `[ w -- ]` or `[ [ -- w ]
\ -- ]` with x and y widths 0 to 2, or FETCHED with x and y cell types.
: TWINS-OF ( n n n -- n ) {: fam:n x:n y:n :} fam  x 2 lshift or  y 10 lshift or ;
: TWIN-FAM ( n -- n ) 3 and ;
: TWIN-X ( n -- n ) 2 rshift 255 and ;
: TWIN-Y ( n -- n ) 10 rshift 255 and ;

\ Nests the top, or two twins it pushes, in QF-W, then runs or joins them.
: G-NEST ( n -- ) {: lvl:n :}
   GS-DEPTH 0 >  2 PROP:RND% 0<> and if
      K-NEST  3 PROP:RND% NT-ONE-EXEC +  4 PROP:RND%  OP+  GS-POP drop exit
   then
   4 PROP:RND% {: fam:n :}
   fam FETCHED = if
      3 PROP:RND% {: l:n :}  l DRAW-TYPE l DRAW-TYPE
   else 3 PROP:RND% 3 PROP:RND% then {: x:n y:n :}
   K-NEST  5 PROP:RND%  4 PROP:RND% 1+  OP+ FLIP+
   fam x y TWINS-OF OPS-N @ 1- OP-C ! ;

\ A runner, an apply runner, a defer, a print, a QF-W run, a run of a value not known as a
\ literal that throws nothing, a call of a word that may throw and a rethrow may throw; a
\ RECURSE throws only what its word throws otherwise, as the checker proves by induction.
: OP-THROWS? ( n -- bool ) {: op:n :}
   op OP-KIND @ op OP-A @ op OP-B @ {: k:n a:n b:n :}
   k K-RW =  k K-RP = or  k K-RUN = or  k K-APPLY = or if true exit then
   k K-READ = if a 0<> exit then
   k K-EXEC = if op OP-C @ 0<> exit then
   k K-CALL = if a H-BODY @ BODY-THROWS? exit then
   k K-IF =  k K-ZERO = or if a BODY-THROWS?  b BODY-THROWS? or exit then
   k K-NEST = if a NT-RUN2 =  a NT-EXEC = or  a NT-ONE-EXEC = or  a NT-ONE-RUN2 = or exit then
   k K-CATCH = if b 3 and CF-RETHROW = exit then
   k K-LOOP = if a BODY-THROWS? exit then
   k K-RECUR = if b CF-RETHROW 1+ = exit then
   false ;

: BODY-THROWS-NOW ( n -- bool )
   BODY-HEAD @ begin dup 0< 0= while
      dup OP-THROWS? if drop true exit then
      OP-NEXT @
   repeat drop false ;

: THROWS-INSTALL ( -- ) [: BODY-THROWS-NOW ;] is BODY-THROWS? ;
THROWS-INSTALL

: RUNNER-TOP? ( -- bool ) GS-DEPTH 0 > if 0 GS-PICK 2 < else false then ;

: CATCH-KIND ( -- n ) 4 PROP:RND% dup CK-RUNNER =  RUNNER-TOP? 0= and if drop CK-KEEP then ;

\ After a body that leaves a value: drop it with the code, rethrow, or drop the code and
\ read the value, run when it is known and takes and leaves nothing, else stored.
: RESHAPE-FOLLOW ( n bool -- n ) {: s:n known:bool :}
   4 PROP:RND% {: f:n :}
   f CF-EXEC < if f exit then
   f CF-EXEC =  s 0= and  known and if f exit then
   s DRAW-TYPE 2 lshift CF-STORE or ;

\ A catch of a literal that keeps the stack's shape, leaves a value or throws, or of a
\ runner's tick over the top.
: G-CATCH ( n -- ) {: lvl:n :}
   CATCH-KIND {: kind:n :}
   kind CK-RUNNER = if
      0 GV-PICK PIN  K-CATCH 0 GS-PICK DRAW-TYPE 2 PROP:RND% OP+  GS-POP drop
      kind OPS-N @ 1- OP-C ! exit
   then
   kind CK-RESHAPE = if 3 PROP:RND% else NONE then {: s:n :}
   0 -1 -1 UNKNOWN-VAR UNKNOWN-VAR s lvl 1+  true NEXT-LIT !  GEN-BODY {: b:n :}
   s 0< if 2 PROP:RND% else s LAST-VAR @ KNOWN? RESHAPE-FOLLOW then {: f:n :}
   K-CATCH b f OP+  kind OPS-N @ 1- OP-C !
   s 0< 0=  f CF-RETHROW = and if s LAST-VAR @ GS-PUSH then ;

: G-STORE-OR-PUSH ( n n -- ) {: k:n lvl:n :}
   k 2 = 0 GS-PICK CELL-SHAPE? 0= and if lvl G-PUSH exit then
   k lvl G-ON-STACK ;

\ Pushes a literal of shape 0 that does the facts f and, in a definition that
\ declares x, half the time reads it first.
: FACT-LIT ( n -- ) {: f:n :}
   CUR-BODY @ {: outer:n :}
   BODY-NEW {: b:n :}
   true b B-LIT !  b CUR-BODY !
   LOCALS-ON @ if 2 PROP:RND% 0= if K-READ 2 PROP:RND% 0 OP+ then then
   f RENDERS and 0<> if K-RW OP0+ then
   f PARSES and 0<> if K-RP OP0+ then
   b BODY-READS b B-READS !  outer CUR-BODY !
   b 0 LIT-PUSHED ;

\ A value a loop carries: of shape 0, half the time a literal that does drawn facts.
: LOOP-VALUE ( n -- ) {: s:n :}
   s 0=  2 PROP:RND% 0<> and if 4 PROP:RND% FACT-LIT exit then
   s 0 PUSH-SHAPE ;

: KEEP-COPY ( -- ) K-DUP OP0+  0 GS-COPY  G-STORE ;
: RUN-COPY ( -- ) K-DUP OP0+  0 GS-COPY  0 G-EXEC ;
: SWAP-TOP ( -- ) K-SWAP OP0+  GS-SWAP ;

\ A pass's work on the value on top.
: SLOT-PASS ( -- )
   0 GS-PICK {: s:n :}
   2 PROP:RND% 0<>  2 PROP:RND% 0<> {: keep:bool run:bool :}
   2 PROP:RND% 0<> if
      keep if KEEP-COPY then  run if RUN-COPY then
   else
      run if RUN-COPY then  keep if KEEP-COPY then
   then
   3 PROP:RND% 0= if exit then
   keep if true PASS-KEEPS ! then
   DROP-TOP  s LOOP-VALUE
   4 PROP:RND% 0= if KEEP-COPY then
   4 PROP:RND% 0= if RUN-COPY then ;

\ Pushes a loop's start, kept in a cell one time in three.
: LOOP-START ( -- )
   2 PROP:RND% 0= if 0 else 3 PROP:RND% then LOOP-VALUE
   3 PROP:RND% 0= if KEEP-COPY then ;

\ The checker knows a value a loop carries as any quotation, which may throw.
: CARRIED-SLOTS ( n -- ) 0 ?do true i GS-AT GT !  -1 i GS-AT GO ! loop ;

: G-LOOP ( -- )
   true LOOP-DRAWN !
   3 PROP:RND% 0= if 2 else 1 then {: slots:n :}
   slots 0 ?do LOOP-START loop
   0 GV-PICK  slots 2 = if 1 GV-PICK else -1 then {: v0:n v1:n :}
   slots CARRIED-SLOTS
   CUR-BODY @ {: outer:n :}
   BODY-NEW CUR-BODY !
   slots 1 = if SLOT-PASS else
      2 PROP:RND% 0<> if SLOT-PASS SWAP-TOP SLOT-PASS SWAP-TOP
      else SWAP-TOP SLOT-PASS SWAP-TOP SLOT-PASS then
   then
   CUR-BODY @ {: b:n :}  outer CUR-BODY !
   K-LOOP b  4 PROP:RND% slots 2 lshift or  OP+
   v0 0 GV-PICK false UNION  GS-N @ 1- GV !
   slots 2 = if v1 1 GV-PICK false UNION  GS-N @ 2 - GV ! then
   slots CARRIED-SLOTS
   3 PROP:RND% {: k:n :}
   k 0= if G-STORE then  k 1 = if 0 G-EXEC then ;

: GEN-OP ( n -- ) {: lvl:n :}
   GS-DEPTH 5 >= if lvl CONSUME-TOP exit then
   lvl IF-OK? if 3 PROP:RND% 0= if lvl G-IF exit then then
   lvl 0=  GS-DEPTH 3 < and if 6 PROP:RND% 0= if G-LOOP exit then then
   21 PROP:RND% {: k:n :}
   k 20 = if lvl G-CATCH exit then
   k 19 = if lvl G-NEST exit then
   k 17 = if lvl G-KEEP-JOIN exit then
   k 0= if lvl G-PUSH exit then
   k 1 = if G-FETCH exit then
   k 11 = if lvl G-PAIR exit then
   k 12 = if lvl G-LIT-STORE exit then
   k 13 = if lvl G-CALL exit then
   k 14 = if lvl IF-OK? if lvl G-IF else lvl G-PUSH then exit then
   k 15 = if K-RW OP0+ exit then
   k 16 = if K-RP OP0+ exit then
   GS-DEPTH 0= if lvl G-PUSH exit then
   k 18 = if lvl G-KEEP-RUN exit then
   k lvl G-STORE-OR-PUSH ;

0 constant NO-PAIR
1 constant PAIR-HAND               \ through an apply runner
2 constant PAIR-KEEP               \ the quotation kept in a cell, then run
3 constant PAIR-RETURN             \ the hand returned after the run
4 constant PAIR-CALL               \ QF-H2 hands its inputs to QF-H1, a pair helper
5 constant PAIRS
PAIRS TYPED-BUFFER PAIR-COUNT n
TYPED-VARIABLE HOLD bool           \ the first ops leave the value the body returns

: PAIR-OP ( n n -- ) {: h:n lvl:n :}
   h H-PAIR @ {: k:n :}
   1 k PAIR-COUNT +!
   k PAIR-CALL = if 0 lvl CALL-OF exit then
   0 GS-PICK 1 GS-PICK < if K-SWAP OP0+ GS-SWAP then
   0 GS-PICK DRAW-TYPE {: t:n :}
   k PAIR-KEEP = if
      2 PROP:RND% 0<> {: own:bool :}
      own if K-DUP OP0+  0 GS-COPY then
      0 GV-PICK PIN  K-STORE t 0 OP+  GS-POP drop
      own 0= if K-FETCH t 0 OP+  t TY-LEVEL PUSH-KNOWN then
   then
   k PAIR-RETURN = if
      K-OVER OP0+  1 GS-COPY  K-SWAP OP0+  GS-SWAP  true HOLD !
   then
   t G-APPLY ;

\ The first op of the next body drawn, set by its drawer; LEAD-H is the helper a lead calls or is in.
0 constant NO-LEAD
1 constant LEAD-KEEP-RUN
2 constant LEAD-KEEP
3 constant LEAD-RUN
4 constant LEAD-CALL
5 constant LEAD-PAIR
6 constant LEAD-END
7 constant LEAD-REC
8 constant LEAD-REC-Z
9 constant LEAD-FACT
variable LEAD
variable LEAD-H

MOST-LEVEL 1- constant LEAN       \ a literal drawn here has no ops but its lead's

\ A hand for a recursive helper: half are literals that do one thing.
: PUSH-HAND ( n n -- ) {: s:n lvl:n :}
   4 PROP:RND% {: k:n :}
   k 1 = if s lvl PUSH-SHAPE exit then
   k 1 > if
      s 0= if LEAD-FACT else 2 PROP:RND% 0<> if LEAD-RUN else LEAD-KEEP then then
      LEAD !
   then s LEAN PUSH-LIT ;

\ Keeps the top in a cell of its declared type t or, one time in four, a drawn
\ one.
: KEEP-AS ( n -- ) {: t:n :}
   4 PROP:RND% 3 = if G-STORE exit then  K-STORE t 0 OP+  GS-POP drop ;

: BOXED? ( n n -- bool ) {: h:n at:n :} h H-BOX @ 1 at lshift and 0<> ;

\ Opens the records, then keeps, runs or keeps and leaves one input, or leaves
\ both for the body's end to drop, return or run.
: END-INPUT ( n n -- ) {: h:n lvl:n :}
   h H-NIN @ {: nin:n :}
   nin 0 ?do h i BOXED? if K-UNBOX nin 1- i - 0 OP+ then loop
   nin 2 = if 2 PROP:RND% 0<> else false then {: low:bool :}
   low if K-SWAP OP0+ GS-SWAP then
   low 0= nin 2 = and if h H-IN1 @ else h H-IN0 @ then {: t:n :}
   4 PROP:RND% {: k:n :}
   k 1 = if t KEEP-AS exit then
   k 2 = if lvl G-EXEC exit then
   k 3 = if K-DUP OP0+  0 GS-COPY  t KEEP-AS then ;

: CALL-REC ( n n -- ) {: h:n lvl:n :}
   h H-NIN @ 0 ?do h i IN-SHAPE lvl PUSH-HAND loop  h lvl CALL-OF ;

: CALL-REC-Z ( n n -- ) {: h:n lvl:n :}
   2 PROP:RND% 0<> if h lvl CALL-REC exit then
   LEAD-REC LEAD !  0 LEAN PUSH-LIT  0 KEEP-AS ;

\ A helper's cell states no facts for its input's hands.
: LEAD-OP ( n -- ) {: lvl:n :}
   LEAD @ {: k:n :}
   NO-LEAD LEAD !
   k LEAD-KEEP-RUN = if 0 GS-PICK 3 3 PROP:RND% 1+ KEEP-TYPES KEEP-RUN exit then
   k LEAD-KEEP = if G-STORE exit then
   k LEAD-RUN = if lvl G-EXEC exit then
   k LEAD-CALL = if
      LEAD-H @ {: h:n :}
      2 PROP:RND% 0<> if LEAD-RUN else LEAD-KEEP then LEAD !
      h 0 IN-SHAPE lvl PUSH-LIT  h lvl CALL-OF
   then
   k LEAD-PAIR = if LEAD-H @ lvl PAIR-OP exit then
   k LEAD-END = if LEAD-H @ lvl END-INPUT exit then
   k LEAD-REC = if LEAD-H @ lvl CALL-REC exit then
   k LEAD-REC-Z = if LEAD-H @ lvl CALL-REC-Z exit then
   k LEAD-FACT = if 2 PROP:RND% 0<> if K-RW else K-RP then OP0+ then ;

: GEN-BODY-NOW ( n n n n n n n -- n )
   {: nin:n in0:n in1:n v0:n v1:n out:n lvl:n :}
   NEXT-LIT @ IN-THROWS @ IN-ORIGINS @ {: lit:bool in-t:bool origins:bool :}
   false NEXT-LIT !  true IN-THROWS !  false IN-ORIGINS !
   CUR-BODY @ GS-BASE @ CUR-LIT @ {: outer:n base:n encl:n :}
   BODY-NEW {: b:n :}
   lit if b CUR-LIT !  true b B-LIT !  nin b B-NIN !  in0 b B-IN ! then
   b CUR-BODY !  GS-N @ GS-BASE !
   nin 0 > if in0 v0 IN-VAR GS-PUSH  in-t TOP-THROWS!  origins if 0 TOP-ORIGIN! then then
   nin 1 > if in1 v1 IN-VAR GS-PUSH  origins if 1 TOP-ORIGIN! then then
   lit LOCALS-ON @ and if
      2 PROP:RND% 0= if K-READ 2 PROP:RND% 0 OP+ then
   then
   LEAD @ {: lead:n :}
   false HOLD !  lvl LEAD-OP  HOLD @ {: hold:bool :}
   hold if 1 GS-BASE +! then
   lvl MOST-LEVEL <  lead LEAD-END < if true else 4 PROP:RND% 3 = then and if
      begin lvl 0= if 3 else 2 then PROP:MORE?  OPS-N @ OPS-BUDGET < and
      while lvl GEN-OP repeat
   then
   hold if
      NONE lvl CLOSE  -1 GS-BASE +!  1 0 GS-PICK 0 GV-PICK KEPT
   else out lvl CLOSE then
   lit if b BODY-READS b B-READS ! then
   GS-BASE @ GS-N !  base GS-BASE !  outer CUR-BODY !  encl CUR-LIT !  b ;

: GEN-INSTALL ( -- ) [: GEN-BODY-NOW ;] is GEN-BODY ;
GEN-INSTALL

\ The hands of a RECURSE: an input by its place, or a literal.
2 constant LITERAL

: HAND-DRAW ( n n -- n ) {: h:n at:n :}
   3 PROP:RND% {: k:n :}
   k 2 = if LITERAL exit then
   k 1 = h H-NIN @ 2 = and if
      h 0 IN-SHAPE h 1 IN-SHAPE = if 1 at - exit then
   then at ;

: KEEP-INPUT ( n -- ) 0<> if K-SWAP OP0+ GS-SWAP then DROP-TOP ;

\ Input from, with above values on it, becomes the hand at place to.
: MOVED ( n n n n -- ) {: h:n from:n to:n above:n :}
   h from BOXED?  h to BOXED? {: was:bool is:bool :}
   was is xor if is if K-BOX else K-UNBOX then above 0 OP+ then ;

: LIT-HAND ( n n n -- ) {: h:n at:n lvl:n :}
   h at IN-SHAPE lvl PUSH-HAND  h at BOXED? if K-BOX 0 0 OP+ then ;

: ONE-HAND ( n n -- ) {: h:n lvl:n :}
   h 0 HAND-DRAW LITERAL = if DROP-TOP  h 0 lvl LIT-HAND then ;

: TWO-HANDS ( n n -- ) {: h:n lvl:n :}
   h 0 HAND-DRAW  h 1 HAND-DRAW {: a:n b:n :}
   a LITERAL =  b LITERAL =  and if
      DROP-TOP DROP-TOP  h 0 lvl LIT-HAND  h 1 lvl LIT-HAND exit
   then
   b LITERAL = if a KEEP-INPUT  h a 0 0 MOVED  h 1 lvl LIT-HAND exit then
   a LITERAL = if
      b KEEP-INPUT  h b 1 0 MOVED  h 0 lvl LIT-HAND  K-SWAP OP0+  GS-SWAP exit
   then
   a b = if a KEEP-INPUT  K-DUP OP0+  0 GS-COPY else
      a 0<> if K-SWAP OP0+ GS-SWAP then
   then
   h a 0 1 MOVED  h b 1 0 MOVED ;

\ The arm that recurs; it may keep what RECURSE leaves.
: REC-ARM ( n -- n ) {: h:n :}
   CUR-BODY @ GS-BASE @ {: outer:n base:n :}
   BODY-NEW {: b:n :}
   b CUR-BODY !  GS-N @ GS-BASE !
   h H-NIN @ 0 ?do h i IN-SHAPE PUSH-KNOWN  0 GV-PICK INPUT! loop
   h  1  h H-NIN @ 1 = if ONE-HAND else TWO-HANDS then
   K-RECUR h 0 OP+
   3 PROP:RND% 0= if 2 PROP:RND% 1+ OPS-N @ 1- OP-B ! then
   h H-OUT @ 0< 0= if
      3 PROP:RND% 2 = if
         K-DUP OP0+  K-STORE h H-OUT @ TY-LEVEL DRAW-TYPE 0 OP+
      then
   then
   GS-BASE @ GS-N !  base GS-BASE !  outer CUR-BODY !  b ;

\ No output, input 0's type in or a drawn one.
: REC-OUT-DRAW ( n -- n ) {: in:n :}
   6 PROP:RND% {: k:n :}
   k 4 < if -1 exit then
   k 4 = if in else 3 PROP:RND% DRAW-TYPE then ;

\ Level 0 more often than not: most programs with deeper types are rejected for
\ reasons RECURSE has no part in.
: REC-TYPE-DRAW ( -- n )
   2 PROP:RND% 0= if 0 else 3 PROP:RND% then DRAW-TYPE ;

: GEN-REC ( n -- ) {: h:n :}
   true h H-REC !  true h H-DECL !  false h H-KR !  NO-PAIR h H-PAIR !  -1 h H-PASS !
   2 PROP:RND% 1+ {: nin:n :}
   nin h H-NIN !
   REC-TYPE-DRAW {: in:n :}
   in h H-IN0 !
   nin 2 = if
      3 PROP:RND% case
         0 of in endof
         1 of in TY-LEVEL DRAW-TYPE endof
         >r 3 PROP:RND% DRAW-TYPE r>
      endcase
   else -1 then h H-IN1 !
   in REC-OUT-DRAW h H-OUT !
   3 PROP:RND% case
      0 of 0 endof
      1 of 1 nin lshift 1- endof
      >r 1 nin lshift PROP:RND% r>
   endcase h H-BOX !
   nin 2 = if 2 PROP:RND% 0<> else false then h H-FLIP !
   2 PROP:RND% 0<> h H-ONCE !  2 PROP:RND% 0<> h H-LATE !
   h CALLABLE-N !
   h LEAD-H !  LEAD-END LEAD !
   nin h 0 IN-SHAPE h 1 IN-SHAPE KNOWN-VAR KNOWN-VAR
   h H-OUT @ 0< if NONE else h H-OUT @ TY-LEVEL then 1 GEN-BODY {: end:n :}
   h REC-ARM {: arm:n :}
   BODY-NEW dup h H-BODY !  CUR-BODY !
   K-ZERO end arm OP+ FLIP+  h OPS-N @ 1- OP-C ! ;

: H-IN-DRAW ( bool -- n ) {: decl:bool :}
   decl if 3 PROP:RND% DRAW-TYPE else 3 PROP:RND% then ;

: H-OUT-DRAW ( bool -- n ) {: decl:bool :}
   decl 2 PROP:RND% 0<> and if 3 PROP:RND% DRAW-TYPE else -1 then ;

\ An unsigned helper's output and which inputs its body typed or passed on.
: H-INFER ( n n n -- ) {: h:n v0:n v1:n :}
   LAST-NOUT @ 0 > if LAST-OUT @ else -1 then h H-OUT !
   LAST-VAR @ 0< if false else LAST-VAR @ KNOWN? then h H-OUT-KNOWN !
   v0 KNOWN? if 1 else 0 then  v1 KNOWN? if 2 else 0 then  or h H-PIN !
   false h H-OUT-PICK !
   LAST-VAR @ 0< if 0 h H-OUT-FROM ! exit then
   LAST-VAR @ ROOT {: r:n :}
   r VAR-PICK @ h H-OUT-PICK !
   r v0 ROOT = if 1 else 0 then  r v1 ROOT = if 2 else 0 then  or
   h H-OUT-FROM ! ;

: PAIR-DRAW ( n -- n ) {: h:n :}
   h 1 =  0 H-PAIR @ NO-PAIR <> and if
      3 PROP:RND% 0<> if PAIR-CALL exit then
   then
   4 PROP:RND% 0<> if NO-PAIR exit then
   3 PROP:RND% 1+ ;

: PAIR-INS ( n -- ) {: h:n :}
   h H-PAIR @ PAIR-CALL = if 0 H-IN0 @ 0 H-IN1 @ else 2 PROP:RND% 1+ dup 1- then
   2 PROP:RND% 0<> if swap then  h H-IN1 !  h H-IN0 ! ;

: GEN-HELPER ( n -- ) {: h:n :}
   3 PROP:RND% 0= dup h H-LOCALS !  LOCALS-ON !
   REC-FIRST @ h 0= and if h GEN-REC exit then
   h PAIR-DRAW dup h H-PAIR !  NO-PAIR <> {: pair:bool :}
   pair if false else 2 PROP:RND% 0<> then {: decl:bool :}
   pair if false else 4 PROP:RND% 0= then {: kr:bool :}
   decl kr 0= and if 3 PROP:RND% 2 = if h GEN-REC exit then then
   false h H-REC !  0 h H-BOX !
   pair if 2 else kr if 1 else 3 PROP:RND% then then {: nin:n :}
   decl h H-DECL !  nin h H-NIN !  kr h H-KR !
   pair if h PAIR-INS else
      kr if
         2 PROP:RND% 1+  decl if DRAW-TYPE then
      else nin 0 > if decl H-IN-DRAW else -1 then then h H-IN0 !
      nin 1 > if
         2 PROP:RND% 0<> if h H-IN0 @ else decl H-IN-DRAW then
      else -1 then h H-IN1 !
   then
   decl H-OUT-DRAW h H-OUT !
   nin 2 = if 2 PROP:RND% 0<> else false then h H-FLIP !
   h CALLABLE-N !
   decl if KNOWN-VAR else UNKNOWN-VAR then dup IN-VAR swap IN-VAR {: v0:n v1:n :}
   decl if h h H-OUT @ AS-SHAPE dup 0< if drop NONE then else FREE then {: out:n :}
   kr if LEAD-KEEP-RUN LEAD ! then
   pair if h LEAD-H !  LEAD-PAIR LEAD ! then
   -1 h H-PASS !  true IN-ORIGINS !
   nin h 0 IN-SHAPE h 1 IN-SHAPE v0 v1 out 0 GEN-BODY h H-BODY !
   LAST-NOUT @ 0 > if LAST-ORIGIN @ h H-PASS ! then
   decl 0= if h v0 v1 H-INFER then ;

\ The last helper that keeps and runs its input, -1 when none does.
: KR-HELPER ( -- n )
   -1  HELPERS-N @ 0 ?do i H-KR @ if drop i then loop ;

\ The last recursive helper, -1 when none is.
: REC-HELPER ( -- n )
   -1  HELPERS-N @ 0 ?do i H-REC @ if drop i then loop ;

: GEN-Z ( -- )
   2 PROP:RND% 0<> dup Z-BOOL ! BOOL-LIVE !
   3 PROP:RND% 0= dup Z-LOCALS !  LOCALS-ON !
   Z-LOCALS @ if 2 PROP:RND% 0<> if 2 PROP:RND% DRAW-TYPE else -1 then else -1 then Z-IN !
   HELPERS-N @ CALLABLE-N !
   KR-HELPER {: kr:n :}
   kr 0< 0= if
      2 PROP:RND% 0<> if kr LEAD-H !  LEAD-CALL LEAD ! then
   then
   REC-HELPER {: rec:n :}
   rec 0< 0=  LEAD @ NO-LEAD = and if
      4 PROP:RND% 3 <> if rec LEAD-H !  LEAD-REC-Z LEAD ! then
   then
   Z-IN @ 0< if 0 -1 else 1 Z-IN @ TY-LEVEL then -1 KNOWN-VAR -1 NONE 0 GEN-BODY Z-BODY !
   BOOL-LIVE @ if Z-BODY @ CUR-BODY !  K-BDROP OP0+ then
   false BOOL-LIVE !  false LOCALS-ON ! ;

: GEN-PROGRAM ( -- )
   AST-RESET  0 VARS-N !  0 GS-N !  0 GS-BASE !  false BOOL-LIVE !
   false LOCALS-ON !  false NEXT-LIT !  false JOIN-INPUT !  false PICK-INPUT !  false Z-LOCALS !  -1 Z-IN !
   false LOOP-DRAWN !  false PASS-KEEPS !
   0 HELPERS-N !  NO-LEAD LEAD !  1 PROGRAMS +!
   begin
      HELPERS-N @ 0= REC-FIRST @ and if true else
         REC-FIRST @ if 4 PROP:RND% 3 = else true then
         HELPERS-N @ HELPERS-CAP < and if 3 PROP:MORE? else false then
      then
   while
      HELPERS-N @ GEN-HELPER  1 HELPERS-N +!
   repeat
   GEN-Z ;

\ RENDERING. The variant writes each flipped op and helper reordered; a run
\ form writes each `execute` as RUN-FORM says.
TYPED-VARIABLE VARIANT bool
0 constant DIRECT
1 constant BY-CATCH
2 constant BY-RSTACK
3 constant BY-HELPER
4 constant BY-EX                  \ the typed forms
5 constant BY-EX-LIT
6 constant BY-EX-TICK
7 constant BY-INLINE              \ each call of an unsigned helper as its body
8 constant BY-COPIES              \ each RECURSE as a call of a copy
variable RUN-FORM
3 constant COPIES                 \ the word itself the last
variable COPY-AT                  \ the copy being written, 0 the deepest
256 TYPED-BUFFER CELL-USED bool
256 TYPED-BUFFER FIELD-USED bool       \ a record of the type, stored to through its field
256 TYPED-BUFFER RUNNER-USED bool
256 TYPED-BUFFER APPLY-USED bool
3 TYPED-BUFFER EX-USED bool
variable FACTS-USED
TYPED-VARIABLE PICK-USED bool
TYPED-VARIABLE W-USED bool
TYPED-VARIABLE RUN2-USED bool
TYPED-VARIABLE FLAG-USED bool     \ QF-F, the flag of `until` and `while`
variable WIDTHS-USED              \ bit 3 * family + width

\ The type of level lvl that every value of its shape fits: an input does no
\ facts, and the value and an input's input may do `renders parses`.
: RUN-CELL ( n -- n ) {: lvl:n :}
   lvl  lvl 1+ 0 ?do i 1 and 0= if 3 i 1 lshift 2 + lshift or then loop ;

: USE-FACTS ( n -- ) FACTS-USED @ or FACTS-USED ! ;

: USE-RUNNER ( n -- ) {: t:n :}
   true t RUNNER-USED !  t TY-LEVEL 0 > if t TY-IN TY-FACTS USE-FACTS then ;

: USE-TWIN ( n n -- ) {: fam:n x:n :}
   fam FETCHED = if true x CELL-USED ! exit then
   1 fam 3 * x + lshift WIDTHS-USED @ or WIDTHS-USED ! ;

: MARK-NEST ( n -- ) {: op:n :}
   op OP-A @ op OP-C @ {: tail:n c:n :}
   op OP-B @ 0 >  tail NT-ONE-PICK <> or if true W-USED ! then
   tail NT-RUN2 =  tail NT-ONE-RUN2 = or if true RUN2-USED ! then
   tail NT-RUN2 <  tail NT-ONE-PICK = or if true PICK-USED ! then
   tail NT-ONE-EXEC >= if exit then
   c TWIN-FAM c TWIN-X USE-TWIN  c TWIN-FAM c TWIN-Y USE-TWIN ;

: MARK-OP ( n -- ) {: op:n :}
   op OP-KIND @ {: k:n :}
   k K-NEST = if op MARK-NEST exit then
   k K-RW = if RENDERS USE-FACTS then
   k K-RP = if PARSES USE-FACTS then
   k K-PICK = k K-PAIR = or if true PICK-USED ! then
   k K-STORE =  op OP-C @ 0<> and if true op OP-A @ FIELD-USED ! exit then
   k K-STORE = k K-FETCH = or k K-UNDER = or if true op OP-A @ CELL-USED ! then
   k K-DUP2 = k K-STORE2 = or if
      true op OP-A @ CELL-USED !  true op OP-B @ CELL-USED !
   then
   k K-RUN = if op OP-A @ USE-RUNNER then
   k K-APPLY = if true op OP-A @ APPLY-USED ! then
   k K-LOOP =  op OP-B @ 3 and 2 >= and if true FLAG-USED ! then
   k K-CATCH = if
      op OP-C @ CK-RUNNER = if op OP-A @ USE-RUNNER then
      op OP-B @ 3 and CF-STORE = if true op OP-B @ 2 rshift CELL-USED ! then
   then
   k K-EXEC =  RUN-FORM @ BY-EX >= and  RUN-FORM @ BY-INLINE < and if
      true op OP-A @ RUN-CELL CELL-USED !  true op OP-A @ EX-USED !
   then ;

: MARK-USES ( -- )
   256 0 ?do
      false i CELL-USED !  false i FIELD-USED !  false i RUNNER-USED !  false i APPLY-USED !
   loop
   3 0 ?do false i EX-USED ! loop
   0 FACTS-USED !  false PICK-USED !  false W-USED !  false RUN2-USED !  false FLAG-USED !  0 WIDTHS-USED !
   OPS-N @ DRAWN-OPS @ ?do i MARK-OP loop ;

: FACT-LIT+ ( n -- ) {: f:n :}
   s" [: " T+
   f RENDERS and 0<> if s" QF-RW " T+ then
   f PARSES and 0<> if s" QF-RP " T+ then
   s" ;]" T+ ;

: CELL-DECL+ ( n -- ) {: t:n :}
   s" TYPED-VARIABLE " T+ t CELL-NAME+ s"  " T+ t TYPE+ SEP+ ;

: FIELD-NAME+ ( n -- ) CELL-NAME+ s" F" T+ ;

: FIELD-DECL+ ( n -- ) {: t:n :}
   s" TYPED-VARIABLE " T+ t FIELD-NAME+ s"  qfrec<" T+ t TYPE+ s" >" T+ SEP+ ;

: RUNNER-DECL+ ( n -- ) {: t:n :}
   s" : " T+ t RUNNER-NAME+ s"  ( " T+ t TYPE+ s"  -- ) " T+
   t TY-LEVEL 0 > if t TY-IN TY-FACTS FACT-LIT+ s"  swap " T+ then
   s" execute ;" T+ SEP+ ;

: APPLY-DECL+ ( n -- ) {: t:n :}
   s" : " T+ t APPLY-NAME+ s"  ( " T+ t TY-IN TYPE+ s"  " T+ t TYPE+
   s"  -- ) execute ;" T+ SEP+ ;

: EX-NAME+ ( n -- ) s" QF-EX" T+ N+ ;

: EX-BODY+ ( n -- ) s" dup " T+ RUN-CELL CELL-NAME+ s"  ! execute ;" T+ ;

: EX-DECL+ ( n -- ) {: s:n :}
   s" : " T+ s EX-NAME+ s"  " T+ s EX-BODY+ SEP+ ;

: WIDTH+ ( n -- ) {: w:n :}
   w 0= if s" u8" else w 1 = if s" u16" else s" cell" then then T+ ;

: TWIN-NAME+ ( n n -- ) {: fam:n w:n :}
   s" QF-" T+  s" OLN" STR:DATA fam + c@ TC+
   w 0= if s" 8" else w 1 = if s" 16" else s" C" then then T+ ;

: TWIN-DECL+ ( n n -- ) {: fam:n w:n :}
   s" : " T+ fam w TWIN-NAME+ s"  ( -- [ " T+
   fam 0= if s" -- " T+ w WIDTH+ then
   fam 1 = if w WIDTH+ s"  --" T+ then
   fam 2 = if s" [ -- " T+ w WIDTH+ s"  ] --" T+ then
   s"  ] ) " T+  fam 0= if s" [: 1 ;] ;" else s" [: drop ;] ;" then T+ SEP+ ;

: ANY-FIELD? ( -- bool )
   256 0 ?do i FIELD-USED @ if true unloop exit then loop  false ;

: ANY-BOX? ( -- bool )
   HELPERS-N @ 0 ?do i H-BOX @ 0<> if true unloop exit then loop  false ;

: HEADER+ ( -- )
   MARK-USES
   FACTS-USED @ RENDERS and 0<> if s" defer QF-RW ( -- renders )" T+ SEP+ then
   FACTS-USED @ PARSES and 0<> if s" defer QF-RP ( -- parses )" T+ SEP+ then
   PICK-USED @ if s" : QF-PICK2 ( a a -- a ) drop ;" T+ SEP+ then
   W-USED @ if s" : QF-W ( a -- [ a a -- ] ) drop [: 2drop ;] ;" T+ SEP+ then
   RUN2-USED @ if s" : QF-RUN2 ( a a [ a a -- ] -- ) execute ;" T+ SEP+ then
   9 0 ?do WIDTHS-USED @ 1 i lshift and 0<> if i 3 / i 3 mod TWIN-DECL+ then loop
   ANY-BOX? if s" STRUCTURE qfbox<a> FIELD v a ;STRUCTURE" T+ SEP+ then
   ANY-FIELD? if s" STRUCTURE qfrec<a> DERIVE addr FIELD v a ;STRUCTURE" T+ SEP+ then
   RUN-FORM @ BY-HELPER = if s" : QF-ID ;" T+ SEP+ then
   FLAG-USED @ if s" TYPED-VARIABLE QF-F bool" T+ SEP+ then
   256 0 ?do i CELL-USED @ if i CELL-DECL+ then loop
   256 0 ?do i FIELD-USED @ if i FIELD-DECL+ then loop
   256 0 ?do i RUNNER-USED @ if i RUNNER-DECL+ then loop
   256 0 ?do i APPLY-USED @ if i APPLY-DECL+ then loop
   RUN-FORM @ BY-EX-LIT = if exit then
   3 0 ?do i EX-USED @ if i EX-DECL+ then loop ;

: FLIPPED? ( n -- bool ) OP-FLIP @ VARIANT @ and ;
: H-FLIPPED? ( n -- bool ) H-FLIP @ VARIANT @ and ;

defer BODY+ ( n -- )

: STORE-OF+ ( n -- ) CELL-NAME+ s"  ! " T+ ;

: IF+ ( n -- ) {: op:n :}
   op OP-C @ 1 = if s" swap " T+ then
   op OP-C @ 2 = if s" rot " T+ then
   op FLIPPED? if
      s" 0= if " T+ op OP-B @ BODY+ s" else " T+ op OP-A @ BODY+
   else
      s" if " T+ op OP-A @ BODY+ s" else " T+ op OP-B @ BODY+
   then s" then " T+ ;

: PAIR+ ( n -- ) {: op:n :}
   op FLIPPED? if
      op OP-B @ BODY+ op OP-A @ BODY+ s" swap QF-PICK2 " T+ exit
   then
   op OP-A @ BODY+ op OP-B @ BODY+ s" QF-PICK2 " T+ ;

: DUP2+ ( n -- ) {: op:n :}
   s" dup " T+
   op FLIPPED? if op OP-B @ STORE-OF+ op OP-A @ STORE-OF+ exit then
   op OP-A @ STORE-OF+ op OP-B @ STORE-OF+ ;

: STORE2+ ( n -- ) {: op:n :}
   op FLIPPED? if
      s" swap " T+ op OP-B @ STORE-OF+ op OP-A @ STORE-OF+ exit
   then
   op OP-A @ STORE-OF+ op OP-B @ STORE-OF+ ;

: UNDER+ ( n -- ) {: op:n :}
   op OP-B @ 0<>  op FLIPPED? xor if
      s" >r " T+ op OP-A @ CELL-NAME+ s"  @ r> " T+ exit
   then
   op OP-A @ CELL-NAME+ s"  @ swap " T+ ;

: EXEC+ ( n -- ) {: s:n :}
   RUN-FORM @ {: f:n :}
   f BY-EX = if s EX-NAME+ s"  " T+ exit then
   f BY-EX-LIT = if s" [: " T+ s EX-BODY+ s" ] execute " T+ exit then
   f BY-EX-TICK = if s" ['] " T+ s EX-NAME+ s"  execute " T+ exit then
   f BY-CATCH = if s" catch drop " T+ exit then
   f BY-RSTACK = if s" >r r> execute " T+ exit then
   f BY-HELPER = if s" QF-ID execute " T+ exit then
   s" execute " T+ ;

\ A helper that declares x is never inlined: its readers would change owner.
: INLINED? ( n -- bool ) {: h:n :}
   h H-DECL @ 0=  h H-LOCALS @ 0= and  RUN-FORM @ BY-INLINE = and ;

: LOCALS+ ( -- ) s" 5 {: x:n :} " T+ ;

\ Runs the text's word on the value under above others.
: UNDER-OF+ ( n str -- ) {: above:n s:str :}
   above 0 > if s" swap " T+ then  s T+  above 0 > if s" swap " T+ then ;

: BOX+ ( n -- ) s" QFBOX:MAKE " UNDER-OF+ ;

: H-NAME+ ( n -- ) s" QF-H" T+ 1+ N+ ;
: COPY-NAME+ ( n n -- ) {: h:n copy:n :}
   h H-NAME+  copy COPIES 1- < if s" U" T+ copy N+ then ;

: CALL+ ( n -- ) {: op:n :}
   op OP-A @ {: h:n :}
   h INLINED? if h H-BODY @ BODY+ exit then
   h H-NIN @ 0 ?do h i BOXED? if h H-NIN @ 1- i - BOX+ then loop
   h H-FLIPPED? if s" swap " T+ then
   h H-REC @ if op OP-C @ N+ s"  " T+ then
   h H-NAME+ s"  " T+ ;

: FOLLOW+ ( n -- ) {: f:n :}
   f CF-RETHROW = if s" dup 0<> if throw then drop " else s" drop " then T+ ;

\ A caught RECURSE is `[: RECURSE ;] catch`, its code then dropped or rethrown.
: RECUR+ ( n -- ) {: op:n :}
   op OP-A @ op OP-B @ {: h:n caught:n :}
   h H-FLIPPED? if s" swap " T+ then
   h H-ONCE @ if s" 0 " else s" r> " then T+
   caught 0 > if s" [: " T+ then
   RUN-FORM @ BY-COPIES = if h COPY-AT @ 1- COPY-NAME+ s"  " T+ else s" RECURSE " T+ then
   caught 0 > if s" ;] catch " T+ caught 1- FOLLOW+ then ;

: CATCH+ ( n -- ) {: op:n :}
   op OP-A @ op OP-B @ op OP-C @ {: a:n b:n kind:n :}
   b 3 and {: f:n :}
   kind CK-RUNNER = if s" ['] " T+ a RUNNER-NAME+ s"  catch " T+ f FOLLOW+ exit then
   s" [: " T+ a BODY+  kind CK-THROW = if s" 1 throw " T+ then  s" ;] catch " T+
   f FOLLOW+
   kind CK-RESHAPE <> if exit then
   f CF-DROP = if s" drop " T+ then
   f CF-EXEC = if s" execute " T+ then
   f CF-STORE = if b 2 rshift STORE-OF+ then ;

\ The deepest copy's recursive arm: drops all and leaves a do-nothing output.
: DEAD-END+ ( n -- ) {: h:n :}
   h H-ONCE @ 0= if s" drop " T+ then
   h H-NIN @ 0 ?do s" drop " T+ loop
   h H-OUT @ 0< if exit then
   h H-OUT @ TY-LEVEL 0= if s" [: ;] " else s" [: drop ;] " then T+ ;

: REC-ARM+ ( n n -- ) {: h:n b:n :}
   RUN-FORM @ BY-COPIES =  COPY-AT @ 0= and if h DEAD-END+ exit then
   h H-ONCE @ 0= if s" 1- >r " T+ then  b BODY+ ;

: END-ARM+ ( n n -- ) {: h:n b:n :}
   h H-ONCE @ 0= if s" drop " T+ then  b BODY+ ;

: ZERO+ ( n -- ) {: op:n :}
   op OP-C @ op OP-A @ op OP-B @ {: h:n end:n arm:n :}
   h H-ONCE @ 0= if s" dup " T+ then
   h H-LATE @ op FLIPPED? xor if
      s" 0<> if " T+ h arm REC-ARM+ s" else " T+ h end END-ARM+
   else
      s" 0= if " T+ h end END-ARM+ s" else " T+ h arm REC-ARM+
   then s" then " T+ ;

: WS+ ( n -- ) 0 ?do s" QF-W " T+ loop ;

\ A twin, x or y of c, nested k times.
: TWIN+ ( n n n -- ) {: fam:n x:n k:n :}
   fam FETCHED = if x CELL-NAME+ s"  @ " T+ else fam x TWIN-NAME+ s"  " T+ then
   k WS+ ;

\ The variant pushes y first.
: NEST+ ( n -- ) {: op:n :}
   op OP-A @ op OP-B @ op OP-C @ {: tail:n k:n c:n :}
   tail NT-ONE-EXEC >= if
      k WS+
      tail NT-ONE-EXEC = if s" dup dup QF-W " T+ 0 EXEC+ then
      tail NT-ONE-RUN2 = if s" dup dup QF-W QF-RUN2 " T+ then
      tail NT-ONE-PICK = if s" dup QF-PICK2 drop " T+ then
      exit
   then
   tail NT-BACK =  tail NT-OVER = or {: kept:bool :}
   op FLIPPED? if
      c TWIN-FAM c TWIN-Y k TWIN+  c TWIN-FAM c TWIN-X k TWIN+
      kept if s" dup rot " else s" swap " then T+
   else
      c TWIN-FAM c TWIN-X k TWIN+  kept if s" dup " T+ then  c TWIN-FAM c TWIN-Y k TWIN+
   then
   tail NT-PICK = if s" QF-PICK2 drop " T+ then
   tail NT-BACK = if s" QF-PICK2 swap QF-PICK2 drop " T+ then
   tail NT-OVER = if s" QF-PICK2 over QF-PICK2 2drop " T+ then
   tail NT-RUN2 = if s" over QF-W QF-RUN2 " T+ then
   tail NT-EXEC = if s" over QF-W " T+ 0 EXEC+ then ;

\ Forms 0 to 3: `do`, `?do`, `begin until` and `begin while repeat`.
: LOOP+ ( n -- ) {: op:n :}
   op OP-B @ 3 and {: form:n :}
   form 0= if s" 2 0 do " T+ then
   form 1 = if s" 2 0 ?do " T+ then
   form 2 = if s" begin " T+ then
   form 3 = if s" begin QF-F @ while " T+ then
   op OP-A @ BODY+
   form 2 < if s" loop " T+ then
   form 2 = if s" QF-F @ until " T+ then
   form 3 = if s" repeat " T+ then ;

: OP-TEXT+ ( n -- ) {: op:n :}
   op OP-A @ {: a:n :}
   op OP-KIND @ case
      K-LIT of s" [: " T+ a BODY+ s" ;] " T+ endof
      K-DUP of s" dup " T+ endof
      K-SWAP of s" swap " T+ endof
      K-DROP of s" drop " T+ endof
      K-OVER of s" over " T+ endof
      K-STORE of
         op OP-C @ 0<> if a FIELD-NAME+ s"  QFREC:V ! " T+ else a STORE-OF+ then
      endof
      K-FETCH of a CELL-NAME+ s"  @ " T+ endof
      K-EXEC of a EXEC+ endof
      K-RUN of a RUNNER-NAME+ s"  " T+ endof
      K-APPLY of a APPLY-NAME+ s"  " T+ endof
      K-PICK of s" QF-PICK2 " T+ endof
      K-CALL of op CALL+ endof
      K-IF of op IF+ endof
      K-RW of s" QF-RW " T+ endof
      K-RP of s" QF-RP " T+ endof
      K-PAIR of op PAIR+ endof
      K-DUP2 of op DUP2+ endof
      K-STORE2 of op STORE2+ endof
      K-UNDER of op UNDER+ endof
      K-ZERO of op ZERO+ endof
      K-RECUR of op RECUR+ endof
      K-CATCH of op CATCH+ endof
      K-BOX of a BOX+ endof
      K-UNBOX of a s" QFBOX:UNMAKE " UNDER-OF+ endof
      K-NEST of op NEST+ endof
      K-READ of a 0= if s" x drop " else s" x . " then T+ endof
      K-LOOP of op LOOP+ endof
      s" drop " T+
   endcase ;

: BODY-NOW+ ( n -- )
   BODY-HEAD @ begin dup 0< 0= while dup OP-TEXT+ OP-NEXT @ repeat drop ;

: RENDER-INSTALL ( -- ) [: BODY-NOW+ ;] is BODY+ ;
RENDER-INSTALL

: SIG-IN+ ( n n -- ) {: h:n at:n :}
   h at BOXED? if s" qfbox<" T+ then
   at 0= if h H-IN0 @ else h H-IN1 @ then TYPE+
   h at BOXED? if s" >" T+ then  s"  " T+ ;

: HELPER-SIG+ ( n -- ) {: h:n :}
   h H-DECL @ 0= if exit then
   s" ( " T+
   h H-FLIPPED? if
      h 1 SIG-IN+ h 0 SIG-IN+
   else
      h H-NIN @ 0 ?do h i SIG-IN+ loop
   then
   h H-REC @ if s" n " T+ then
   s" --" T+
   h H-OUT @ 0< 0= if s"  " T+ h H-OUT @ TYPE+ then
   s"  ) " T+ ;

: COPY+ ( n n -- ) {: h:n copy:n :}
   copy COPY-AT !
   s" : " T+ h copy COPY-NAME+ s"  " T+ h HELPER-SIG+
   h H-FLIPPED? if h H-REC @ if s" >r swap r> " else s" swap " then T+ then
   h H-LOCALS @ if LOCALS+ then
   h H-BODY @ BODY+ s" ;" T+ SEP+ ;

: HELPER+ ( n -- ) {: h:n :}
   h H-REC @  RUN-FORM @ BY-COPIES = and if 0 else COPIES 1- then {: from:n :}
   COPIES from ?do h i COPY+ loop ;

: Z+ ( -- )
   s" : QF-Z ( " T+ Z-BOOL @ if s" bool " T+ then
   Z-IN @ 0< 0= if Z-IN @ TYPE+ s"  " T+ then  s" -- ) " T+
   Z-LOCALS @ if LOCALS+ then
   Z-BODY @ BODY+ s" ;" T+ SEP+ ;

: PROGRAM+ ( -- )
   HEADER+  HELPERS-N @ 0 ?do i HELPER+ loop  Z+ ;

: RENDER ( bool -- ) VARIANT !  DIRECT RUN-FORM !  0 TEXT-N !  PROGRAM+ ;
: RENDER-FORM ( n -- ) RUN-FORM !  false VARIANT !  0 TEXT-N !  PROGRAM+ ;

: ANY-FLIP? ( -- bool )
   OPS-N @ 0 ?do i OP-FLIP @ if true unloop exit then loop
   HELPERS-N @ 0 ?do i H-FLIP @ if true unloop exit then loop
   false ;

\ Whether op runs a nest's QF-W with `execute`.
: NEST-EXEC? ( n -- bool ) {: op:n :}
   op OP-KIND @ K-NEST = 0= if false exit then
   op OP-A @ NT-EXEC =  op OP-A @ NT-ONE-EXEC = or ;

: ANY-EXEC? ( -- bool )
   OPS-N @ 0 ?do
      i OP-KIND @ K-EXEC =  i NEST-EXEC? or if true unloop exit then
   loop  false ;

\ Whether every value the program executes has a cell's shape; QF-W's never does.
: EXECS-TYPED? ( -- bool )
   OPS-N @ 0 ?do
      i NEST-EXEC? if false unloop exit then
      i OP-KIND @ K-EXEC =  i OP-A @ CELL-SHAPE? 0= and if false unloop exit then
   loop true ;

\ Whether no value the program executes leaves an output.
: EXECS-BARE? ( -- bool )
   OPS-N @ 0 ?do
      i OP-KIND @ K-EXEC =  i OP-A @ SH-NOUT @ 0<> and if false unloop exit then
   loop true ;

\ THE MODEL's values: a literal (its body), an opaque value (its type) or a
\ do-nothing value (its shape); a probe is an opaque or do-nothing input that
\ a helper run alone is tested for keeping.
0 constant V-LIT
1 constant V-OPAQUE
2 constant V-INERT
3 constant V-PROBE-OPAQUE
4 constant V-PROBE-INERT

: PLAIN ( n -- n ) dup V-PROBE-OPAQUE >= if 2 - then ;

256 constant MV-CAP
MV-CAP TYPED-BUFFER MV-KIND n
MV-CAP TYPED-BUFFER MV-ARG n
variable MV-N
variable EFFECTS
TYPED-VARIABLE UNSAFE bool
variable REC-DEPTH                \ the RECURSEs the running recursive helper has left
variable WHERE                    \ -1 while QF-Z runs, -2 a literal alone, else the helper alone
TYPED-VARIABLE ESCAPED bool       \ a reader escapes
TYPED-VARIABLE STALE bool         \ a cell a catch left stale is read
TYPED-VARIABLE QUIET bool         \ note an escape in ESCAPED only: a probe runs
variable ACTS                     \ definition runs so far
variable CUR-ACT                  \ the running definition's run
variable PASS                     \ the running loop's pass from 1, 0 none
TYPED-VARIABLE CARRIED bool       \ a loop's pass keeps or hands on a value that does not fit

\ A literal's value is its body plus 1024 times the run of the definition
\ that made it.
: LIT-OF ( n -- n ) CUR-ACT @ 10 lshift or ;
: BODY-OF ( n -- n ) 1023 and ;
: ACT-OF ( n -- n ) 10 rshift ;
: NEW-ACT ( -- ) 1 ACTS +!  ACTS @ CUR-ACT ! ;

: LIT-READER? ( n n -- bool ) {: kind:n arg:n :}
   kind V-LIT = if arg BODY-OF B-READS @ else false then ;

: READER? ( n n -- bool ) over V-PROBE-OPAQUE >= if 2drop true else LIT-READER? then ;

: MPUSH ( n n -- ) {: kind:n arg:n :}
   MV-N @ MV-CAP >= if E-STR-CAPACITY throw then
   kind MV-N @ MV-KIND !  arg MV-N @ MV-ARG !  1 MV-N +! ;

: MPEEK ( n -- n n ) {: k:n :}
   MV-N @ 1- k - {: at:n :}
   at 0< if s" model: the stack ran out" PROP:FAIL then
   at MV-KIND @  at MV-ARG @ ;

: MPOP ( -- n n ) 0 MPEEK  -1 MV-N +! ;

\ Path choices: a run takes the recorded ones, then 0 for new ones; the next
\ path turns the last 0 to 1 and forgets what followed it. FLIP is the choice
\ the running path turned, -1 on the first.
TYPED-VARIABLE CHOICES ^VEC:vector<bool>
variable CHOICE-AT
variable FLIP

: CHOOSE ( -- bool )
   CHOICE-AT @ {: at:n :}
   at CHOICES @ VEC:COUNT >= if false CHOICES @ VEC:PUSH ! then
   at 1+ CHOICE-AT !  CHOICES @ at VEC:AT @ ;

: NEXT-PATH? ( -- bool )
   begin CHOICES @ VEC:COUNT 0 > while
      CHOICES @ VEC:COUNT 1- {: last:n :}
      CHOICES @ last VEC:AT @ 0= if true CHOICES @ last VEC:AT !  last FLIP !  true exit then
      CHOICES @ last VEC:RESIZE-N
   repeat false ;

\ Frame k is the k-th body a path starts: the choices made before it and the
\ last state its runs ended in, each in ENDS after the one before and its
\ cells' count.
101 constant PRUNED               \ the throw of a path that repeats an earlier one
102 constant TOO-LONG             \ the throw of an unpruned run past PATHS-LEFT
TYPED-VARIABLE PRUNING bool       \ cleared while P7 runs the model unpruned
variable PATHS-LEFT               \ the paths an unpruned run may still take
variable BODY-ORD                 \ the bodies the running path has started
TYPED-VARIABLE FRAME-AT ^VEC:vector<n>
TYPED-VARIABLE FRAME-END ^VEC:vector<n>
TYPED-VARIABLE ENDS ^VEC:vector<n>

: PATHS-NEW ( -- )
   HEAP:ALLOCATOR 0 [type] bool VEC:NEW CHOICES !
   HEAP:ALLOCATOR 0 [type] n VEC:NEW FRAME-AT !
   HEAP:ALLOCATOR 0 [type] n VEC:NEW FRAME-END !
   HEAP:ALLOCATOR 0 [type] n VEC:NEW ENDS !  true PRUNING ! ;

: PATHS-CLEAR ( -- )
   CHOICES @ 0 VEC:RESIZE  FRAME-AT @ 0 VEC:RESIZE  FRAME-END @ 0 VEC:RESIZE
   ENDS @ 0 VEC:RESIZE  -1 FLIP ! ;

\ Forgets the frames started after the turned choice, the last frames.
: FRAMES-KEEP ( -- )
   0  FRAME-AT @ VEC:COUNT 0 ?do FRAME-AT @ i VEC:AT @ FLIP @ <= if 1+ then loop {: k:n :}
   FRAME-AT @ k VEC:RESIZE-N  FRAME-END @ k VEC:RESIZE-N ;

: BODY-START ( -- n )
   BODY-ORD @ {: k:n :}  1 BODY-ORD +!
   k FRAME-AT @ VEC:COUNT = if
      CHOICE-AT @ FRAME-AT @ VEC:PUSH !  -1 FRAME-END @ VEC:PUSH !
   then
   FRAME-AT @ k VEC:AT @ CHOICE-AT @ <> if s" model: a replayed path starts a body elsewhere" PROP:FAIL then
   k ;

\ EFFECTS, then each stack entry's kind and value; ENDS' count holds the depth.
: END-CELLS ( -- n ) MV-N @ 2 * 1+ ;

: END-CELL ( n -- n ) {: i:n :}
   i 0= if EFFECTS @ exit then
   i 1- 2 /mod {: odd:n at:n :}
   odd 0= if at MV-KIND @ else at MV-ARG @ then ;

: END-SAME? ( n -- bool ) {: r:n :}
   ENDS @ r 1+ VEC:AT @ END-CELLS <> if false exit then
   END-CELLS 0 ?do ENDS @ r 2 + i + VEC:AT @ i END-CELL <> if false unloop exit then loop
   true ;

: END-SEEN? ( n -- bool ) {: k:n :}
   FRAME-END @ k VEC:AT @ begin dup 0< 0= while
      dup END-SAME? if drop true exit then
      ENDS @ swap VEC:AT @
   repeat drop false ;

: END+ ( n -- ) {: k:n :}
   ENDS @ VEC:COUNT {: r:n :}
   FRAME-END @ k VEC:AT @ ENDS @ VEC:PUSH !  END-CELLS ENDS @ VEC:PUSH !
   END-CELLS 0 ?do i END-CELL ENDS @ VEC:PUSH ! loop
   r FRAME-END @ k VEC:AT ! ;

\ A path that made every choice up to here as the one before passes an end
\ that one recorded.
: BODY-END ( n -- ) {: k:n :}
   PRUNING @ 0= if exit then
   FLIP @ CHOICE-AT @ >= if exit then
   k END-SEEN? if PRUNED throw then
   k END+ ;

512 constant WHY-CAP
WHY-CAP BUFFER: WHY
variable WHY-N
: WHY$ ( -- str ) WHY WHY-N @ >str ;

\ Whether this is the first rule broken; the reason is written after the
\ program's text and moved to WHY.
: BROKE? ( -- bool ) UNSAFE @ if false exit then  true UNSAFE ! true ;

: WHY-CLOSE ( n -- ) {: from:n :}
   TEXT-N @ from - WHY-CAP min {: len:n :}
   TEXT from + WHY len BYTE-COPY  len WHY-N !  from TEXT-N ! ;

: WHERE+ ( -- )
   WHERE @ -2 = if s" a literal run alone: " T+ then
   WHERE @ 0< 0= if s" QF-H" T+ WHERE @ 1+ N+ s"  run alone: " T+ then ;

0 constant CTX-STORE                \ a value is stored in a cell of type t
1 constant CTX-HAND                 \ handed to an input of type t
2 constant CTX-RETURN               \ returned as a declared output of type t

: CONTEXT+ ( n n -- ) {: ctx:n t:n :}
   WHERE+
   ctx CTX-STORE = if s" stored in " T+ t CELL-NAME+ s"  " T+ then
   ctx CTX-HAND = if s" handed to " T+ then
   ctx CTX-RETURN = if s" returned as " T+ then
   t TYPE+ ;

: DID-WHY ( n n n -- ) {: ctx:n t:n eff:n :}
   QUIET @ if exit then
   PASS @ 0 > if true CARRIED ! then
   BROKE? 0= if exit then
   TEXT-N @  ctx t CONTEXT+  s" , a quotation that does" T+ eff FACTS+
   WHY-CLOSE ;

: GOT-WHY ( n n n -- ) {: ctx:n t:n got:n :}
   QUIET @ if exit then
   PASS @ 0 > if true CARRIED ! then
   BROKE? 0= if exit then
   TEXT-N @  ctx t CONTEXT+  s" , one of type " T+ got TYPE+  WHY-CLOSE ;

\ A reader is kept: stored, handed to a value that may keep it, returned or
\ held past the literal it is made in.
: ESCAPED? ( -- bool ) true ESCAPED !  QUIET @ if false exit then  BROKE? ;

: ESCAPE ( str -- ) {: what:str :}
   ESCAPED? 0= if exit then
   TEXT-N @  WHERE+  what T+  WHY-CLOSE ;

: KEPT-WHY ( n n -- ) {: ctx:n t:n :}
   ESCAPED? 0= if exit then
   TEXT-N @  ctx t CONTEXT+  s" , a quotation that reads a local" T+  WHY-CLOSE ;

: SUBTYPE? ( n n -- bool ) {: got:n want:n :}
   got TY-LEVEL want TY-LEVEL <> if false exit then
   got TY-FACTS want TY-FACTS invert and 0<> if false exit then
   want TY-LEVEL 0= if true exit then
   want TY-IN got TY-IN RECURSE ;

defer RUN-BODY ( n -- )

\ Runs literal b with an opaque hand of t's input; it fits when it does no
\ more than t states.
: LIT-FITS ( n n n -- ) {: b:n t:n ctx:n :}
   EFFECTS @ MV-N @ {: saved:n depth:n :}
   0 EFFECTS !
   t TY-LEVEL 0 > if V-OPAQUE t TY-IN MPUSH then
   b RUN-BODY
   MV-N @ depth <> if s" model: a stored literal left values" PROP:FAIL then
   EFFECTS @ t TY-FACTS invert and 0<> if ctx t EFFECTS @ DID-WHY then
   saved EFFECTS ! ;

: FITS-PLAIN ( n n n n -- ) {: kind:n arg:n t:n ctx:n :}
   kind V-INERT = if exit then
   kind V-OPAQUE = if
      arg t SUBTYPE? 0= if ctx t arg GOT-WHY then exit
   then
   arg BODY-OF t ctx LIT-FITS ;

: FITS ( n n n n -- ) {: kind:n arg:n t:n ctx:n :}
   kind arg READER? if ctx t KEPT-WHY then
   kind PLAIN arg t ctx FITS-PLAIN ;

: RUN-OPAQUE ( n -- ) {: t:n :}
   t TY-LEVEL 0 > if MPOP t TY-IN CTX-HAND FITS then
   EFFECTS @ t TY-FACTS or EFFECTS ! ;

\ A do-nothing value stands for an input the body does not know, which may keep its hand.
: RUN-INERT ( n -- ) {: s:n :}
   s SH-NIN @ 0 ?do
      MPOP READER? if s" a quotation that reads a local handed to an input" ESCAPE then
   loop
   s SH-NOUT @ 0 > if V-INERT s SH-OUT @ MPUSH then ;

\ Whether a reader that literal b made stands on the stack after b ran.
: HELD-PAST ( n -- ) {: b:n :}
   MV-N @ 0 ?do
      i MV-KIND @ i MV-ARG @ LIT-READER? if
         i MV-ARG @ BODY-OF B-ENCL @ b = if
            s" a quotation that reads a local outlives the literal it is made in" ESCAPE
         then
      then
   loop ;

: RUN-VALUE ( n n -- ) swap PLAIN swap {: kind:n arg:n :}
   kind V-LIT = if arg BODY-OF RUN-BODY  arg BODY-OF HELD-PAST exit then
   kind V-OPAQUE = if arg RUN-OPAQUE exit then
   arg RUN-INERT ;

\ The value k places down fits declared input type t but for its outer facts: a
\ quotation type inside an input's counts as kept, while what the word does with
\ the value is judged where it does it.
: INNER-FITS ( n n -- ) {: k:n t:n :}
   t TY-LEVEL 0= if exit then
   k MPEEK {: kind:n arg:n :}
   kind PLAIN arg  t 12 or  CTX-HAND FITS-PLAIN ;

\ A runner of a level-1 type hands its input the literal doing the inner facts.
: RUN-RUNNER ( n -- ) {: t:n :}
   0 t INNER-FITS
   MPOP {: kind:n arg:n :}
   t TY-LEVEL 0 > if V-LIT t TY-IN TY-FACTS MPUSH then
   kind arg RUN-VALUE ;

: M-APPLY ( n -- ) {: t:n :}
   0 t INNER-FITS
   MPOP {: k:n a:n :}
   0 MPEEK t TY-IN CTX-HAND FITS
   k a RUN-VALUE ;

: M-SWAP ( -- ) MPOP MPOP {: k1:n a1:n k2:n a2:n :} k1 a1 MPUSH k2 a2 MPUSH ;

: M-PICK ( -- )
   MPOP MPOP {: yk:n ya:n xk:n xa:n :}
   CHOOSE if yk ya else xk xa then MPUSH ;

: M-DUP2 ( n n -- ) {: a:n b:n :}
   0 MPEEK a CTX-STORE FITS  MPOP b CTX-STORE FITS ;

: M-STORE2 ( n n -- ) {: a:n b:n :}
   MPOP a CTX-STORE FITS  MPOP b CTX-STORE FITS ;

: M-UNDER ( n -- ) MPOP {: a:n k:n v:n :} V-OPAQUE a MPUSH  k v MPUSH ;

: M-IF ( n n -- ) {: a:n b:n :}
   CHOOSE if b else a then RUN-BODY ;

: M-PAIR ( n n -- ) {: a:n b:n :}
   a RUN-BODY  b RUN-BODY  M-PICK ;

\ Whether a reader this run of a definition made stands at or above from.
: MADE-HERE? ( n -- bool ) {: from:n :}
   MV-N @ from max from ?do
      i MV-KIND @ i MV-ARG @ LIT-READER? if
         i MV-ARG @ ACT-OF CUR-ACT @ = if true unloop exit then
      then
   loop false ;

\ Runs recursive helper h with n RECURSEs left.
: RUN-REC ( n n -- ) {: h:n n:n :}
   REC-DEPTH @ {: outer:n :}
   n REC-DEPTH !  h H-BODY @ RUN-BODY  outer REC-DEPTH ! ;

\ Each input of declared h, on top, fits its type but for its outer facts.
: ARGS-FIT ( n -- ) {: h:n :}
   h H-DECL @ 0= if exit then
   h H-NIN @ 0 ?do
      h H-NIN @ 1- i -  i 0= if h H-IN0 @ else h H-IN1 @ then INNER-FITS
   loop ;

\ What declared h leaves fits its output type and is then an opaque value of
\ it, a probe one that still reads; a literal that reads stays itself, so
\ HELD-PAST and MADE-HERE? still find it.
: RETURNED ( n -- ) {: h:n :}
   h H-DECL @ 0=  h H-OUT @ 0<  or if exit then
   MPOP {: k:n a:n :}
   k PLAIN a h H-OUT @ CTX-RETURN FITS-PLAIN
   k a LIT-READER? if k a else
      k V-PROBE-OPAQUE >= if V-PROBE-OPAQUE else V-OPAQUE then h H-OUT @
   then MPUSH ;

\ Whether a reader is handed to an input h may keep.
: TO-KEEPER ( n -- ) {: h:n :}
   h H-NIN @ 0 ?do
      h H-KEEPS @ 1 i lshift and 0<> if
         h H-NIN @ 1- i - MPEEK READER? if
            s" a quotation that reads a local handed to a word that may keep it" ESCAPE
         then
      then
   loop ;

\ Runs helper h as a call, in a run of its own; what it leaves is from its inputs' place up.
\ A returned reader is judged before RETURNED makes the output opaque.
: M-CALL ( n -- ) {: h:n :}
   h TO-KEEPER  h ARGS-FIT
   MV-N @ h H-NIN @ - {: from:n :}
   CUR-ACT @ {: outer:n :}  NEW-ACT
   h H-REC @ if h MOST-COUNT RUN-REC else h H-BODY @ RUN-BODY then
   from MADE-HERE? if s" a quotation that reads a local returned past it" ESCAPE then
   h RETURNED
   outer CUR-ACT ! ;

\ RECURSE is handed no reader this run made; a copy of the word may be.
: M-RECUR ( n -- ) {: h:n :}
   MV-N @ h H-NIN @ - {: from:n :}
   RUN-FORM @ BY-COPIES <>  from MADE-HERE? and if
      s" a quotation that reads a local handed to RECURSE" ESCAPE
   then
   h ARGS-FIT
   CUR-ACT @ {: outer:n :}  NEW-ACT
   h REC-DEPTH @ 1- RUN-REC
   from MADE-HERE? if s" a quotation that reads a local returned past it" ESCAPE then
   h RETURNED
   outer CUR-ACT ! ;

\ catch runs its literal or runner as `execute` would; a reshaping body's output is then
\ dropped, kept, run or stored.
: M-CATCH ( n -- ) {: op:n :}
   op OP-A @ op OP-B @ op OP-C @ {: a:n b:n kind:n :}
   b 3 and {: f:n :}
   kind CK-RUNNER = if a RUN-RUNNER exit then
   V-LIT a LIT-OF RUN-VALUE
   kind CK-RESHAPE <> if exit then
   f CF-DROP = if MPOP 2drop then
   f CF-EXEC = if MPOP RUN-VALUE then
   f CF-STORE = if MPOP b 2 rshift CTX-STORE FITS then ;

\ Runs a loop of body b one or two passes; a `?do` or `while` (an odd form) may
\ run none.
: M-LOOP ( n n -- ) {: b:n form:n :}
   PASS @ {: outer:n :}  0 PASS !
   form 1 and 0= if true else CHOOSE 0= then if 1 PASS !  b RUN-BODY then
   PASS @ 0 > if CHOOSE if 2 PASS !  b RUN-BODY then then
   outer PASS ! ;

: RUN-OP ( n -- ) {: op:n :}
   op OP-A @ op OP-B @ {: a:n b:n :}
   op OP-KIND @ case
      K-LIT of V-LIT a LIT-OF MPUSH endof
      K-DUP of 0 MPEEK MPUSH endof
      K-SWAP of M-SWAP endof
      K-DROP of MPOP 2drop endof
      K-OVER of 1 MPEEK MPUSH endof
      K-STORE of MPOP a CTX-STORE FITS endof
      K-FETCH of V-OPAQUE a MPUSH endof
      K-EXEC of MPOP RUN-VALUE endof
      K-RUN of a RUN-RUNNER endof
      K-APPLY of a M-APPLY endof
      K-PICK of M-PICK endof
      K-CALL of a M-CALL endof
      K-IF of a b M-IF endof
      K-RW of EFFECTS @ RENDERS or EFFECTS ! endof
      K-RP of EFFECTS @ PARSES or EFFECTS ! endof
      K-PAIR of a b M-PAIR endof
      K-DUP2 of a b M-DUP2 endof
      K-STORE2 of a b M-STORE2 endof
      K-UNDER of a M-UNDER endof
      K-ZERO of REC-DEPTH @ 0 > if CHOOSE else false then if b else a then RUN-BODY endof
      K-RECUR of a M-RECUR endof
      K-NEST of a NT-ONE-EXEC >= if MPOP 2drop then endof
      K-CATCH of op M-CATCH endof
      K-LOOP of a b 3 and M-LOOP endof
   endcase ;

: RUN-BODY-NOW ( n -- )
   BODY-START swap
   BODY-HEAD @ begin dup 0< 0= while dup RUN-OP OP-NEXT @ repeat drop
   BODY-END ;

: MODEL-INSTALL ( -- ) [: RUN-BODY-NOW ;] is RUN-BODY ;
MODEL-INSTALL

\ Each path starts from the state the first did; one PRUNED stops leaves
\ REC-DEPTH, PASS and CUR-ACT as they were where it stopped.
: PATHS ( [ -- ] -- ) {: run :}
   PATHS-CLEAR
   REC-DEPTH @ PASS @ CUR-ACT @ ACTS @ {: depth:n pass:n act:n acts:n :}
   begin
      PRUNING @ 0= if -1 PATHS-LEFT +!  PATHS-LEFT @ 0< if TOO-LONG throw then then
      0 CHOICE-AT !  0 MV-N !  0 EFFECTS !  0 BODY-ORD !  FRAMES-KEEP  acts ACTS !
      run catch {: code:n :}
      code 0<>  code PRUNED <> and if code throw then
      depth REC-DEPTH !  pass PASS !  act CUR-ACT !
   NEXT-PATH? 0= until ;

variable PROBE-AT                 \ the input a run alone probes, -1 none

: HELPER-INPUT ( n n -- ) {: h:n at:n :}
   h H-DECL @ if V-OPAQUE else V-INERT then
   at PROBE-AT @ = if 2 + then
   at 0= if h H-IN0 @ else h H-IN1 @ then MPUSH ;

: HELPER-ALONE ( n -- ) {: h:n :}
   h H-NIN @ 0 ?do h i HELPER-INPUT loop
   h M-CALL ;

: ALONE ( n -- ) {: h:n :}
   h WHERE !  [: WHERE @ HELPER-ALONE ;] PATHS ;

\ Runs literal b alone, with a do-nothing input, as the checker judges a body
\ no path runs.
: LIT-ALONE ( n -- ) {: b:n :}
   b B-NIN @ 0 > if V-INERT b B-IN @ MPUSH then
   NEW-ACT  V-LIT b LIT-OF RUN-VALUE ;

\ Whether helper h run alone may keep input at: escape what is handed there.
: KEEPS? ( n n -- bool ) {: h:n at:n :}
   ESCAPED @ {: e:bool :}
   false ESCAPED !  true QUIET !  at PROBE-AT !
   h ALONE  ESCAPED @
   -1 PROBE-AT !  false QUIET !  e ESCAPED ! ;

: KEEPS! ( n -- ) {: h:n :}
   0 h H-KEEPS !
   0  h H-NIN @ 0 ?do h i KEEPS? if 1 i lshift or then loop  h H-KEEPS ! ;

: ANY-READS? ( -- bool )
   BODIES-N @ 0 ?do i B-READS @ if true unloop exit then loop  false ;

variable ALONE-LIT

: LITS-ALONE ( -- )
   -2 WHERE !
   BODIES-N @ 0 ?do
      i B-LIT @ if i ALONE-LIT !  [: ALONE-LIT @ LIT-ALONE ;] PATHS then
   loop ;

: Z-RUN ( -- )
   NEW-ACT  Z-IN @ 0< 0= if V-OPAQUE Z-IN @ MPUSH then  Z-BODY @ RUN-BODY ;

: MODEL-RESET ( -- )
   false STALE !  false UNSAFE !  0 WHY-N !  false ESCAPED !  0 ACTS !  0 CUR-ACT !
   false QUIET !  -1 PROBE-AT !  0 PASS !  false CARRIED ! ;

\ Runs helper h alone, after finding which inputs it may keep.
: HELPER-RUNS ( n -- ) {: h:n :}
   ANY-READS? if h KEEPS! else 0 h H-KEEPS ! then  h ALONE ;

\ Whether op reads what a catch may leave stale: a reshaping body's output read after
\ `drop`, or a caught RECURSE's output the word returns after `drop`.
: STALE-READER? ( n -- bool ) {: op:n :}
   op OP-KIND @ K-CATCH = if
      op OP-C @ CK-RESHAPE =  op OP-B @ 3 and CF-EXEC >= and exit
   then
   op OP-KIND @ K-RECUR = if
      op OP-B @ CF-DROP 1+ =  op OP-A @ H-OUT @ 0< 0= and exit
   then false ;

\ Such a read is stale when the caught body may throw: a RECURSE when its word may.
: STALE-READ? ( n -- bool ) {: op:n :}
   op STALE-READER? 0= if false exit then
   op OP-KIND @ K-CATCH = if op OP-A @ else op OP-A @ H-BODY @ then BODY-THROWS? ;

\ A stale read is static: the checker rejects it in a body no path runs.
: STALE-SCAN ( -- )
   OPS-N @ DRAWN-OPS @ ?do
      i STALE-READ? if
         true STALE !
         BROKE? if TEXT-N @ s" a read of a cell a catch left stale" T+ WHY-CLOSE then
      then
   loop ;

\ Whether nest op runs one twin with both through the other's QF-W, `a` the
\ first's type, and the second, of another width, does not fit it: a narrower
\ width fits where the type gives it, a wider where it takes it; family 0
\ gives it, families 1 and 2 take it, and each QF-W turns that over.
: WIDTH-MISFIT? ( n -- bool ) {: op:n :}
   op OP-KIND @ K-NEST <> if false exit then
   op OP-A @ NT-RUN2 <>  op OP-A @ NT-EXEC <> and if false exit then
   op OP-C @ {: c:n :}
   c TWIN-FAM FETCHED = if false exit then
   c TWIN-FAM 0= if 0 else 1 then  op OP-B @ + 1 and 0= if
      c TWIN-Y c TWIN-X >
   else c TWIN-Y c TWIN-X < then ;

\ A width that does not fit is static: the checker rejects it in a body no path runs.
: WIDTH-SCAN ( -- )
   OPS-N @ DRAWN-OPS @ ?do
      i WIDTH-MISFIT? if
         BROKE? if TEXT-N @ s" a nest's twin handed where its width does not fit" T+ WHY-CLOSE then
      then
   loop ;

\ Whether the program reads what a catch may leave stale: its forms that move a throw
\ (`catch drop` for `execute`, an inlined call) may change the answer.
: STALE-READER-ANY? ( -- bool )
   OPS-N @ DRAWN-OPS @ ?do i STALE-READER? if true unloop exit then loop  false ;

\ Sets UNSAFE, WHY, ESCAPED, STALE and CARRIED for the drawn program.
: MODEL ( -- )
   MODEL-RESET  STALE-SCAN  WIDTH-SCAN
   HELPERS-N @ 0 ?do i HELPER-RUNS loop
   LITS-ALONE
   -1 WHERE !  [: Z-RUN ;] PATHS ;

\ P6'S PROGRAMS are drawn from texts in which `#` stands for the word's number,
\ `%` for a type `[ -- F ]` and `$` for F's letter; QF-D<letter> does F.
: FILL+ ( str n n -- ) {: s:str t:n w:n :}
   s STR:LEN 0 ?do
      s STR:DATA i + c@ case
         [char] # of w N+ endof
         [char] % of t TYPE+ endof
         [char] $ of t TY-FACTS FACT-CHAR TC+ endof
         dup TC+
      endcase
   loop ;

: STORES-HEADER+ ( -- )
   s" defer QF-D0 ( -- ) defer QF-DR ( -- renders ) " T+
   s" defer QF-DP ( -- parses ) defer QF-DB ( -- renders parses ) " T+
   s" STRUCTURE qfbx<a> DERIVE addr FIELD v a ;STRUCTURE " T+
   s" STRUCTURE qfrf<a> DERIVE addr FIELD p ^a ;STRUCTURE " T+ ;

13 constant PLACES
11 constant VARIANT-PLACES       \ from this one on, inside a MATCH

\ A place's declaration, then its word's input and the code from it to the
\ place's address.
: PLACE$ ( n -- str str )
   case
      0 of s" "
         s" ^% -- )" endof
      1 of s" STRUCTURE qfs# DERIVE addr FIELD r % ;STRUCTURE "
         s" ^qfs# -- ) QFS#:R" endof
      2 of s" STRUCTURE qfs# DERIVE addr FIELD a n FIELD r % FIELD b n ;STRUCTURE "
         s" ^qfs# -- ) QFS#:R" endof
      3 of s" STRUCTURE qfs# DERIVE addr FIELD r ^% ;STRUCTURE "
         s" ^qfs# -- ) QFS#:R @" endof
      4 of s" STRUCTURE qfs# FIELD r ^% ;STRUCTURE "
         s" qfs# -- ) QFS#:UNMAKE" endof
      5 of s" STRUCTURE qfs# DERIVE addr FIELD r qfbx<%> ;STRUCTURE "
         s" ^qfs# -- ) QFS#:R QFBX:V" endof
      6 of s" STRUCTURE qfs# DERIVE addr FIELD r qfrf<%> ;STRUCTURE "
         s" ^qfs# -- ) QFS#:R @ QFRF:UNMAKE" endof
      7 of s" STRUCTURE qfs#<a> DERIVE addr FIELD x a FIELD r % ;STRUCTURE "
         s" ^qfs#<n> -- ) QFS#:R" endof
      8 of s" "
         s" ^qfbx<%> -- ) QFBX:V" endof
      9 of s" "
         s" qfrf<%> -- ) QFRF:UNMAKE" endof
      10 of s" STRUCTURE qfi# DERIVE addr FIELD r % ;STRUCTURE STRUCTURE qfs# DERIVE addr FIELD z n FIELD q qfi# ;STRUCTURE "
         s" ^qfs# -- ) QFS#:Q QFI#:R" endof
      11 of s" SUMTYPE qfs# VARIANT has ^% ;VARIANT VARIANT none ;VARIANT ;SUMTYPE "
         s" qfs# -- ) MATCH qfs# has OF" endof
      >r s" SUMTYPE qfs# VARIANT has qfrf<%> ;VARIANT VARIANT none ;VARIANT ;SUMTYPE "
         s" qfs# -- ) MATCH qfs# has OF QFRF:UNMAKE" r>
   endcase ;

7 constant VALUES

\ A value's declaration, then the code that pushes it.
: VALUE$ ( n -- str str )
   case
      0 of s" "  s" ['] QF-D$" endof
      1 of s" "  s" [: QF-D$ ;]" endof
      2 of s" "  s" ['] QF-D$ QFBX:MAKE QFBX:UNMAKE" endof
      3 of s" : QF-G# ( -- % ) ['] QF-D$ ; "  s" QF-G#" endof
      4 of s" : QF-G# ['] QF-D$ ; "  s" QF-G#" endof
      5 of s" "  s" ['] QF-D$ {: q :} q" endof
      >r s" TYPED-VARIABLE QF-C# % "  s" QF-C# @" r>
   endcase ;

\ A store's declaration, then the store.
: STORE$ ( -- str str )
   4 PROP:RND% 3 <> if s" "  s" !" exit then
   3 PROP:RND% case
      0 of s" : QF-S# ( % ^% -- ) ! ; " endof
      1 of s" : QF-S# ! ; " endof
      >r s" : QF-S# ( a ^a -- ) ! ; " r>
   endcase  s" QF-S#" ;

TYPED-VARIABLE STORES-FIT bool

: STORE-WORD+ ( n -- ) {: w:n :}
   0 DRAW-TYPE {: t:n :}
   0 DRAW-TYPE  5 PROP:RND% 3 < if t and then {: v:n :}
   v t and v <> if false STORES-FIT ! then
   PLACES PROP:RND% {: p:n :}
   p PLACE$ {: place-decl:str place:str :}
   VALUES PROP:RND% VALUE$ {: value-decl:str value:str :}
   STORE$ {: store-decl:str store:str :}
   4 PROP:RND% 3 = {: skips:bool :}
   place-decl t w FILL+  value-decl v w FILL+  store-decl t w FILL+
   s" : QF-W# ( " t w FILL+  place t w FILL+
   skips if s"  depth 1 > if" T+ then
   s"  " T+ value v w FILL+  s"  swap " T+ store t w FILL+
   skips if s"  else drop then" T+ then
   p VARIANT-PLACES >= if s"  ENDOF none OF ENDOF ;MATCH" T+ then
   s"  ; " T+ ;

\ Draws P6's program into TEXT and sets STORES-FIT.
: GEN-STORES ( -- )
   0 TEXT-N !  true STORES-FIT !  STORES-HEADER+
   4 PROP:RND% 1 max 0 ?do i 1+ STORE-WORD+ loop ;

\ THE CHECKER runs a program in a closed text that always throws, so the
\ engine forgets every word the program defined.
TYPED-VARIABLE HELD [ -- renders ]
1001 constant UNDO-RC

public

\ Public only so TRIAL's closed text can reach it.
: RUN-HELD ( -- )
   HELD @ execute  UNDO-RC throw ;

private

: TRIAL ( [ -- renders ] -- )
   HELD !
   [: s" QUOTATION-FACTS-TEST:RUN-HELD" evaluate-closed ;] catch
   dup UNDO-RC = if drop else throw then ;

PTR-VARIABLE SRC-A
variable SRC-U
TYPED-VARIABLE ACCEPTED bool
1024 constant DIAG-CAP
DIAG-CAP BUFFER: DIAG
variable DIAG-N

: DIAG$ ( -- str ) DIAG DIAG-N @ >str ;

\ The rejection's first line.
: DIAG-KEEP ( -- )
   REJECTION:BUFFER$ {: d:str :}
   0 begin dup d STR:LEN < if dup d STR:DATA + c@ 10 <> else false then
   while 1+ repeat
   DIAG-CAP min {: len:n :}
   d STR:DATA DIAG len BYTE-COPY  len DIAG-N ! ;

: COMPILE ( -- ) SRC-A @ SRC-U @ >str evaluate-closed ;

\ A rejection is rc 70 with the checker's diagnostic; any other nonzero rc is
\ rethrown after what the engine wrote.
: CHK ( -- )
   REJECTION:CAPTURE
   ['] COMPILE catch  REJECTION:BUFFER$ STR:LEN {: rc:n diag-u:n :}
   REJECTION:BUFFER-OFF
   rc 0= if true ACCEPTED ! exit then
   rc 70 <>  diag-u 0= or if REJECTION:BUFFER$ TYPE  rc throw then
   DIAG-KEEP  false ACCEPTED ! ;

: ACCEPTS? ( -- bool )
   TEXT$ dup STR:LEN SRC-U ! STR:DATA SRC-A !
   [: CHK ;] TRIAL  ACCEPTED @ ;

variable CALLS
: ANNOUNCE ( str -- )
   1 CALLS +!
   s" quot-facts: " type type s"  case " type CALLS @ FMT:.INT cr ;

\ P1, for the program the checker last answered and the model judged.
: SAFE-IF-ACCEPTED? ( -- bool )
   ACCEPTED @ 0=  UNSAFE @ 0=  or if true exit then
   TEXT-N @ {: from:n :}
   s" the checker accepted it; the model: " T+ WHY$ T+
   TEXT from + TEXT-N @ from - >str PROP:FAIL ;

\ A reader a branch joins with a body's input loads where it is only run or dropped:
\ `f if drop [: x drop ;] then drop` with a quotation input.
true constant BRANCH-JOINS
\ A reader a type variable joins with a body's input loads where it is only run or dropped:
\ `: QF-H1 ( [ -- ] -- ) 5 {: x:n :} [: x drop ;] QF-PICK2 drop ;`.
true constant PICK-JOINS

\ P1, for a rejection that names a reader's escape.
: ESCAPE-JUDGED? ( -- bool )
   ACCEPTED @  ESCAPED @  or if true exit then
   DIAG$ s" error[E-LOCAL-ESCAPE]" STR:STARTS-WITH? 0= if true exit then
   JOIN-INPUT @  BRANCH-JOINS 0=  and if true exit then
   PICK-INPUT @  PICK-JOINS 0=  and if true exit then
   TEXT-N @ {: from:n :}
   s" the checker rejected a reader's escape; the model lets none escape: " T+ DIAG$ T+
   TEXT from + TEXT-N @ from - >str PROP:FAIL ;

\ P1, for a rejection that names a stale read.
: STALE-JUDGED? ( -- bool )
   ACCEPTED @  STALE @  or if true exit then
   DIAG$ s" error[E-STALE-READ]" STR:STARTS-WITH? 0= if true exit then
   TEXT-N @ {: from:n :}
   s" the checker rejected a stale read; the model finds none: " T+ DIAG$ T+
   TEXT from + TEXT-N @ from - >str PROP:FAIL ;

\ P1, for a rejection that names a value a loop carries.
: LOOP-JUDGED? ( -- bool )
   ACCEPTED @  CARRIED @ or  PASS-KEEPS @ or if true exit then
   DIAG$ s" error[E-LOOP-CARRIED]" STR:STARTS-WITH? 0= if true exit then
   TEXT-N @ {: from:n :}
   s" the checker rejected a value a loop carries; no pass keeps the value it starts on, and none keeps or hands on one that does not fit: " T+ DIAG$ T+
   TEXT from + TEXT-N @ from - >str PROP:FAIL ;

\ P1: an accepted program is safe, and one rejected for an escape, a stale read or a
\ loop's carried value has one.
: SOUND? ( -- bool )
   GEN-PROGRAM  false RENDER  TEXT$ PROP:NOTE
   MODEL
   s" P1" ANNOUNCE  ACCEPTS? drop  SAFE-IF-ACCEPTED? drop  ESCAPE-JUDGED? drop  STALE-JUDGED? drop
   LOOP-JUDGED? ;

\ P2: the program and its variant get one answer.
: ONE-ANSWER? ( -- bool )
   GEN-PROGRAM  ANY-FLIP? 0= if true exit then
   false RENDER  s" program: " PROP:NOTE TEXT$ PROP:NOTE
   s" P2" ANNOUNCE  ACCEPTS? {: plain:bool :}
   DIAG-N @ {: plain-diag:n :}
   true RENDER  s" ; variant: " PROP:NOTE TEXT$ PROP:NOTE
   ACCEPTS? {: turned:bool :}
   plain turned xor 0= if true exit then
   plain 0= if plain-diag DIAG-N ! then
   0 TEXT-N !
   plain if s" accepted the program, rejected the variant: " else
      s" rejected the program, accepted the variant: " then T+
   DIAG$ T+  TEXT$ PROP:FAIL ;

: FORM$ ( n -- str ) {: f:n :}
   f BY-CATCH = if s" P3 catch drop" exit then
   f BY-RSTACK = if s" P3 >r r> execute" exit then
   f BY-HELPER = if s" P3 QF-ID execute" exit then
   f BY-EX = if s" P3 QF-EXn" exit then
   f BY-EX-LIT = if s" P3 [: dup QF-<cell> ! execute ;] execute" exit then
   f BY-EX-TICK = if s" P3 ['] QF-EXn execute" exit then
   s" P3 execute" ;

\ P3. A typed form's keep may reject what the program does safely, so only its acceptance of a program
\ the checker rejects is a failure.
: RUNS-AGREE? ( -- bool )
   GEN-PROGRAM  ANY-EXEC? 0= if true exit then
   EXECS-TYPED? if 6 PROP:RND% 1+ else
      EXECS-BARE? if 3 PROP:RND% 1+ else 2 PROP:RND% BY-RSTACK + then
   then {: form:n :}
   form BY-CATCH =  STALE-READER-ANY? and if true exit then
   false RENDER  s" program: " PROP:NOTE TEXT$ PROP:NOTE
   DIRECT FORM$ ANNOUNCE  ACCEPTS? {: plain:bool :}
   DIAG-N @ {: plain-diag:n :}
   form RENDER-FORM  s" ; run form: " PROP:NOTE TEXT$ PROP:NOTE
   form FORM$ ANNOUNCE  ACCEPTS? {: ran:bool :}
   plain ran xor 0= if true exit then
   form BY-EX >=  plain and if true exit then
   plain 0= if plain-diag DIAG-N ! then
   0 TEXT-N !  form FORM$ T+  s" : " T+
   plain if s" accepted the program, rejected the run form: " else
      s" rejected the program, accepted the run form: " then T+
   DIAG$ T+  TEXT$ PROP:FAIL ;

\ Whether each unsigned helper is safe run alone.
: HELPERS-SAFE? ( -- bool )
   MODEL-RESET
   HELPERS-N @ 0 ?do
      i H-DECL @ 0= if i HELPER-RUNS else ANY-READS? if i KEEPS! then then
   loop
   UNSAFE @ 0= ;

: UNSIGNED? ( -- bool )
   HELPERS-N @ 0 ?do i H-DECL @ 0= if true unloop exit then loop  false ;

\ Whether the drawn program and its form get one answer, or, unless both is set, the
\ program is rejected where its form is accepted; p is the property.
: FORM-AGREES? ( n str str bool -- bool ) {: form:n p:str name:str both:bool :}
   false RENDER  s" program: " PROP:NOTE TEXT$ PROP:NOTE
   p ANNOUNCE  ACCEPTS? {: plain:bool :}
   DIAG-N @ {: plain-diag:n :}
   form RENDER-FORM
   s" ; " PROP:NOTE name PROP:NOTE s"  form: " PROP:NOTE TEXT$ PROP:NOTE
   p ANNOUNCE  ACCEPTS? {: formed:bool :}
   plain formed xor 0=  plain both or 0=  or if true exit then
   plain 0= if plain-diag DIAG-N ! then
   0 TEXT-N !
   plain if s" accepted the program, rejected the " else
      s" rejected the program, accepted the " then T+
   name T+  s"  form: " T+  DIAG$ T+  TEXT$ PROP:FAIL ;

\ P4: the program and its inline form get one answer.
: INLINE-AGREES? ( -- bool )
   GEN-PROGRAM  UNSIGNED? 0= if true exit then
   STALE-READER-ANY? if true exit then
   HELPERS-SAFE? 0= if true exit then
   BY-INLINE s" P4" s" inline" true FORM-AGREES? ;

\ An unrolled form may load where its RECURSE is rejected.
false constant BOTH-WAYS \ true with dot habu-judge-an-own-241d2213
: UNROLLED-AGREES? ( -- bool )
   GEN-PROGRAM  BY-COPIES s" P5" s" unrolled" BOTH-WAYS FORM-AGREES? 0= if false exit then
   MODEL  SAFE-IF-ACCEPTED? ;

\ P6: a program of member stores is accepted exactly when each value fits its place.
: STORES-JUDGED? ( -- bool )
   GEN-STORES  TEXT$ PROP:NOTE
   s" P6" ANNOUNCE  ACCEPTS? STORES-FIT @ xor 0= if true exit then
   0 TEXT-N !
   ACCEPTED @ if s" accepted a store of facts its place's type does not state" T+ else
      s" rejected a program whose stores all fit: " T+ DIAG$ T+ then
   TEXT$ PROP:FAIL ;

\ P7 judges a program whose unpruned run takes at most P7-PATHS paths.
2000 constant P7-PATHS
WHY-CAP BUFFER: WHY-FULL

: B+ ( bool -- ) if s" 1" else s" 0" then T+ ;

: ANSWERS+ ( bool bool bool bool -- ) {: u:bool e:bool c:bool st:bool :}
   s" unsafe " T+ u B+  s"  escaped " T+ e B+  s"  carried " T+ c B+  s"  stale " T+ st B+ ;

: PRUNE-AGREES? ( -- bool )
   GEN-PROGRAM  false RENDER  TEXT$ PROP:NOTE
   s" P7" ANNOUNCE
   false PRUNING !  P7-PATHS PATHS-LEFT !
   [: MODEL ;] catch {: code:n :}
   true PRUNING !
   code TOO-LONG = if true exit then
   code 0<> if code throw then
   UNSAFE @ ESCAPED @ CARRIED @ STALE @ WHY-N @ {: u:bool e:bool c:bool st:bool wn:n :}
   WHY WHY-FULL wn BYTE-COPY
   MODEL
   u UNSAFE @ xor  e ESCAPED @ xor or  c CARRIED @ xor or  st STALE @ xor or
   WHY-FULL wn >str WHY$ STR:= 0= or  0= if true exit then
   0 TEXT-N !  s" pruning changed the model's answer: unpruned " T+  u e c st ANSWERS+
   s"  `" T+ WHY-FULL wn >str T+  s" `, pruned " T+  UNSAFE @ ESCAPED @ CARRIED @ STALE @ ANSWERS+
   s"  `" T+ WHY$ T+ s" `" T+  TEXT$ PROP:FAIL ;

\ --dump: DIR/qNNNNN.f, its first line `\ model: safe` or `\ model: unsafe:
\ <reason>`.
: ANSWER+ ( -- )
   s" \ model: " T+
   UNSAFE @ if s" unsafe: " T+ WHY$ T+ else s" safe" T+ then  10 TC+ ;

variable LOCAL-PROGRAMS
variable ESCAPE-PROGRAMS
variable CATCH-PROGRAMS
variable LOOP-PROGRAMS

: ANY-CATCH? ( -- bool )
   OPS-N @ DRAWN-OPS @ ?do
      i OP-KIND @ K-CATCH =  i OP-KIND @ K-RECUR =  i OP-B @ 0 > and  or
      if true unloop exit then
   loop  false ;

: ANY-LOCALS? ( -- bool )
   Z-LOCALS @ if true exit then
   HELPERS-N @ 0 ?do i H-LOCALS @ if true unloop exit then loop  false ;

: DUMP-ONE ( str n -- ) {: dir:str at:n :}
   GEN-PROGRAM  MODEL
   ANY-LOCALS? if 1 LOCAL-PROGRAMS +! then
   ESCAPED @ if 1 ESCAPE-PROGRAMS +! then
   ANY-CATCH? if 1 CATCH-PROGRAMS +! then
   LOOP-DRAWN @ if 1 LOOP-PROGRAMS +! then
   0 TEXT-N !  ANSWER+  false VARIANT !  PROGRAM+
   TEXT-N @ {: len:n :}
   dir T+ s" /q" T+  at 100000 + FMT:INT$ {: d:str :}
   d 1 d STR:LEN 1- STR:SLICE T+  s" .f" T+
   TEXT len + TEXT-N @ len - >str  TEXT len >str  FS:WRITE-ALL ;

: DUMP ( str n n -- ) {: dir:str count:n seed:n :}
   dir FS:MAKE-DIRS  seed PROP:SEED!  true LINES !
   0 LOCAL-PROGRAMS !  0 ESCAPE-PROGRAMS !  0 CATCH-PROGRAMS !  0 LOOP-PROGRAMS !
   count 0 ?do dir i DUMP-ONE loop
   false LINES !
   s" quot-facts: " type count FMT:.INT  s"  programs, " type  LOCAL-PROGRAMS @ FMT:.INT
   s"  declare a local, " type  ESCAPE-PROGRAMS @ FMT:.INT  s"  let a reader escape, " type
   CATCH-PROGRAMS @ FMT:.INT  s"  catch, " type  LOOP-PROGRAMS @ FMT:.INT  s"  draw a loop" type cr ;

: ARG-N ( n -- n ) {: at:n :}
   at SCRIPT-ARGC >= if
      s" quot-facts: a number must follow the flag" EXIT-STATUS:USAGE die
   then
   at SCRIPT-ARGV$ STR:>NUMBER? MATCH option
      none OF s" quot-facts: not a number" EXIT-STATUS:USAGE die ENDOF
      some OF ENDOF
   ;MATCH ;

1500 constant CASES
variable COUNT-ARG
variable SEED-ARG
variable DUMP-AT
TYPED-VARIABLE SOUND-RUN PROP:config
TYPED-VARIABLE ORDER-RUN PROP:config
TYPED-VARIABLE FORM-RUN PROP:config
TYPED-VARIABLE INLINE-RUN PROP:config
TYPED-VARIABLE UNROLL-RUN PROP:config
TYPED-VARIABLE STORES-RUN PROP:config
TYPED-VARIABLE PRUNE-RUN PROP:config

: READ-ARGS ( -- )
   CASES COUNT-ARG !  PROP:DEFAULT-SEED SEED-ARG !  -1 DUMP-AT !
   SCRIPT-ARGC 0 ?do
      i SCRIPT-ARGV$ {: a:str :}
      a s" --count" STR:= if i 1+ ARG-N COUNT-ARG ! then
      a s" --seed" STR:= if i 1+ ARG-N SEED-ARG ! then
      a s" --dump" STR:= if i DUMP-AT ! then
   loop ;

: CONFIGURE ( -- )
   COUNT-ARG @ SOUND-RUN PROP-CONFIG:COUNT !
   SEED-ARG @ SOUND-RUN PROP-CONFIG:SEED !
   COUNT-ARG @ ORDER-RUN PROP-CONFIG:COUNT !
   SEED-ARG @ 1+ ORDER-RUN PROP-CONFIG:SEED !
   COUNT-ARG @ FORM-RUN PROP-CONFIG:COUNT !
   SEED-ARG @ 2 + FORM-RUN PROP-CONFIG:SEED !
   COUNT-ARG @ INLINE-RUN PROP-CONFIG:COUNT !
   SEED-ARG @ 3 + INLINE-RUN PROP-CONFIG:SEED !
   COUNT-ARG @ 3 / 1 max UNROLL-RUN PROP-CONFIG:COUNT !
   SEED-ARG @ 4 + UNROLL-RUN PROP-CONFIG:SEED !
   COUNT-ARG @ 3 / 1 max STORES-RUN PROP-CONFIG:COUNT !
   SEED-ARG @ 5 + STORES-RUN PROP-CONFIG:SEED !
   COUNT-ARG @ PRUNE-RUN PROP-CONFIG:COUNT !
   SEED-ARG @ 6 + PRUNE-RUN PROP-CONFIG:SEED ! ;

\ How often each pair helper was drawn, reductions included.
: PAIRS. ( -- )
   s" quot-facts: " type  PROGRAMS @ FMT:.INT
   s"  programs drawn; pair helpers: hand " type  PAIR-HAND PAIR-COUNT @ FMT:.INT
   s" , keep " type  PAIR-KEEP PAIR-COUNT @ FMT:.INT
   s" , return " type  PAIR-RETURN PAIR-COUNT @ FMT:.INT
   s" , call " type  PAIR-CALL PAIR-COUNT @ FMT:.INT  cr ;

: PROPERTIES ( -- )
   T-RESET  CONFIGURE  false REC-FIRST !
   PAIRS 0 ?do 0 i PAIR-COUNT ! loop  0 PROGRAMS !
   s" quotation facts: an accepted program is safe" T-LABEL
   SOUND-RUN [: SOUND? ;] PROP:CHECK TTRUE
   s" quotation facts: reordered programs get one answer" T-LABEL
   ORDER-RUN [: ONE-ANSWER? ;] PROP:CHECK TTRUE
   s" quotation facts: a run gets one answer whatever reaches it" T-LABEL
   FORM-RUN [: RUNS-AGREE? ;] PROP:CHECK TTRUE
   s" quotation facts: an unsigned helper's call and its body get one answer" T-LABEL
   INLINE-RUN [: INLINE-AGREES? ;] PROP:CHECK TTRUE
   s" quotation facts: pruning keeps the model's answer" T-LABEL
   PRUNE-RUN [: PRUNE-AGREES? ;] PROP:CHECK TTRUE
   s" quotation facts: RECURSE is accepted only where a call of a copy is" T-LABEL
   true REC-FIRST !
   UNROLL-RUN [: UNROLLED-AGREES? ;] PROP:CHECK TTRUE
   s" quotation facts: a store through a member is accepted only where its type allows it" T-LABEL
   STORES-RUN [: STORES-JUDGED? ;] PROP:CHECK TTRUE
   T-LABEL-CLEAR  PAIRS.  T-REPORT ;

public

\ Run with the package closed, as a structure a program declares there would
\ take the package's name.
: MAIN ( -- )
   false LINES !  READ-ARGS  PATHS-NEW
   DUMP-AT @ 0< if PROPERTIES exit then
   DUMP-AT @ 1+ SCRIPT-ARGV$  DUMP-AT @ 2 + ARG-N  DUMP-AT @ 3 + ARG-N DUMP ;

;package

QUOTATION-FACTS-TEST:MAIN
