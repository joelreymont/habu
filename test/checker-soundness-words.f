\ checker-soundness-words.f - the callables, types and linear owner the cases of
\ test/checker-soundness-suite.f name, loaded by the suite and by its subjects.

require src/lib/adt/option.f

package CHECKER-SOUNDNESS
public

STRUCTURE point FIELD x n FIELD y n ;STRUCTURE

: TAKE-U8 ( u8 -- ) drop ;
: TAKE-I64 ( i64 -- ) drop ;
: MK-I64 ( -- i64 ) 300 ;
: MK-U8 ( -- u8 ) 3 ;
: CALL-I64 ( [ i64 -- ] -- ) MK-I64 swap execute ;
: CALL-U8 ( [ u8 -- ] -- ) MK-U8 swap execute ;
: CALL-I64-Q ( [ [ i64 -- ] -- ] -- ) ['] TAKE-I64 swap execute ;
: CALL-U8-Q ( [ [ u8 -- ] -- ] -- ) ['] TAKE-U8 swap execute ;
defer SET-U8 ( u8 -- )
defer SET-I64 ( i64 -- )
defer GET-U8 ( -- u8 )
defer GET-I64 ( -- i64 )

\ A callable declared `[ -- S ]` runs on whatever stack the callee holds.
: TAIL-TWICE ( R [ -- S ] -- S ) dup >r execute r> execute ;
: TAIL-ONCE ( R [ -- S ] -- S ) execute ;
: TAIL-NAMED ( R [ R -- S ] -- S ) execute ;
: TAIL-KEEP ( R [ -- ] -- R ) execute ;
: TAIL-ARG ( R [ n -- ] -- R ) 1 swap execute ;
: TAIL-NEST ( R [ R -- R [ -- S ] ] -- S ) execute execute ;
: TAIL-UNDER ( R [ -- ] -- R ) >r 5 r> execute drop ;
: TAIL-APPLY ( R [ R [ R -- R ] -- R ] [ R -- R ] -- R ) swap execute ;
: TAIL-G ( R [ -- S ] -- S ) >r 5 r> execute ;
: TAIL-PICK1 ( a a -- a ) nip ;
: TAIL-PICK2 ( a a -- a ) drop ;
: TAIL-EQ2 ( a a -- ) 2drop ;
: TAIL-K ( a b [ a b -- ] -- ) execute ;
: TAIL-N3 ( R [ R -- R [ R -- R [ -- S ] ] ] -- S ) execute execute execute ;
: TAIL-D3 ( R [ R [ R [ -- S ] -- S ] -- S ] -- S ) [: TAIL-G ;] swap execute ;
: TAIL-M4 ( R [ R -- R [ R [ R [ -- S ] -- S ] -- S ] ] -- S ) execute [: TAIL-G ;] swap execute ;
: TAIL-RC3 ( R [ -- S ] n -- S ) dup 0 <> IF 1 - >r 7 swap r> RECURSE EXIT THEN drop execute ;
: TAIL-MKT ( -- ) create does> ( R [ -- S ] -- S ) drop execute ;
TAIL-MKT TAIL-T1
: TAIL-MKU ( -- ) create does> ( R [ -- ] -- R ) drop >r 9 r> execute drop ;
TAIL-MKU TAIL-U1
TYPED-VARIABLE TAIL-QA [ -- n ]
defer TAIL-QR ( R [ R -- R ] -- R )
defer TAIL-DF ( R [ R -- S ] -- S )
\ A family argument is read and written, as a pointee is.
STRUCTURE tailvals<a> OPAQUE FIELD data ^a ;STRUCTURE
: TAIL-VPUT ( a tailvals<a> -- ) TAILVALS-UNMAKE ! ;
: TAIL-VK ( R tailvals<[ R -- R ]> -- R ) [: ;] swap TAIL-VPUT ;
: TAIL-VKN ( R tailvals<tailvals<[ R -- R ]>> -- R ) drop ;
: TAIL-RETAG ( tailvals<a> a -- tailvals<a> ) drop ;
: TAIL-RETAGN ( tailvals<tailvals<a>> a -- tailvals<tailvals<a>> ) drop ;
: TAIL-RETAGP ( ^a a -- ^a ) drop ;
: TAIL-STORE ( R ^[ R -- R ] -- R ) [: ;] swap ! ;
\ A view's element type names its storage, whatever record holds the view.
STRUCTURE tailview<a,b,c,d> FIELD view mut-view<a,b,c,d> ;STRUCTURE
: TAIL-TAKEV ( R tailview<p,q,a,[ R -- R ]> -- R tailview<p,q,a,[ R -- R ]> ) ;
\ A literal runs on any stack, so it takes the row of the cell it is stored in.
TYPED-VARIABLE TAIL-QI [ n -- n ]
TYPED-VARIABLE TAIL-Q0 [ -- ]
: TAIL-ST ( ^a a -- ) drop drop ;
: TAIL-PIN ( R [ R -- R ] -- R [ R -- R ] ) ;
: TAIL-TAKE0 ( [ -- ] -- ) drop ;
\ A family built around a literal is a value, as the literal is.
STRUCTURE tailhook<a> DERIVE addr FIELD fn a ;STRUCTURE
TYPED-VARIABLE TAIL-QH tailhook<[ n -- n ]>
: TAIL-TV ( R [ -- a ] -- R a ) execute ;
defer TAIL-HF ( R [ R -- R ] -- R ^tailhook<[ R -- R ]> )
defer TAIL-HG ( R [ R -- R ] -- R [ -- ^tailhook<[ R -- R ]> ] )
\ A literal's open input row binds to the linear value its callee keeps.
DEFLINEAR CHECKER-SOUNDNESS:ltok
: LTOK-KEEP ( CHECKER-SOUNDNESS:ltok -- CHECKER-SOUNDNESS:ltok ) ;
defer LTOK-END ( CHECKER-SOUNDNESS:ltok -- )
: TAIL-DUPAPPLY ( a [ a -- b ] -- a b ) over swap execute ;
: TAIL-APPLY2 ( a [ a -- b ] -- b b ) over over execute >r execute r> ;
defer TAIL-DUPAPPLY-D ( a [ a -- b ] -- a b )
defer TAIL-APPLY2-D ( a [ a -- b ] -- b b )

\ An inferred input that is a literal's own callable, met by a caller's.
: TAIL-T6 IF drop [: ;] THEN [: ;] swap execute execute ;
: TAIL-F6 IF drop [: ;] THEN [: ;] swap finally ;
: TAIL-PICK3 ( a a bool -- a ) IF drop ELSE nip THEN ;
: TAIL-T13 [: ;] true TAIL-PICK3 [: ;] swap execute execute ;
: TAIL-RERUN ( R [ R -- R ] -- R ) dup >r execute r> execute ;

\ A type whose name is the longest a family tail may be.
NEWTYPE wwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwww
CAST: >WIDE ( n -- wwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwww )

\ CS-K90's literal leaves 40 values of that type, so its escape rejection renders
\ about 10 KB as the inferred effect and as much again as the actual callable.
: CAPTURE-PAST$ ( -- str )
   s" CS-K90 ( -- ) [: 0 CHECKER-SOUNDNESS:>WIDE dup dup dup dup dup dup dup dup dup dup dup dup dup dup dup dup dup dup dup dup dup dup dup dup dup dup dup dup dup dup dup dup dup dup dup dup dup dup dup ;] CHECKER-SOUNDNESS:TAIL-ONCE" ;
;package

\ CSLN owns csln, so CS-L22 can mint one and erase it: a top-level DEFLINEAR
\ has no owner to mint it.
package CSLN
public
DEFLINEAR csln
private
LINEAR: MINT ( n -- csln )
LINEAR: ERASE ( csln -- n )
public
: SOME ( n -- option<csln> ) MINT OPTION:SOME ;
: TAKE ( option<csln> -- n ) MATCH option none OF 0 ENDOF some OF ERASE ENDOF ;MATCH ;
;package
