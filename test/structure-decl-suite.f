\ structure-decl-suite.f - behavior and rollback suite for the STRUCTURE
\ declaration front end (src/core/structure-decl.f, package STRUCTURE-DECL).
\ It asserts reject codes, rendered diagnostics, field-entry counts and the
\ generated words. A failure prints F<index> and detail; T-REPORT exits 1.

require src/habu/verify-source.f
require test/decl-diag-capture.f   \ DECL-DIAG: the check tool's own declaration-packet capture
require src/lib/test/assert.f
require src/lib/test/eval.f
require src/lib/test/rejection-text.f
require src/lib/vector.f
require src/lib/heap.f
require src/lib/adt/nullable.f
require src/lib/string.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/process.f
require src/lib/process-command.f
require src/lib/test/ending.f
require src/lib/engine-candidate.f
require src/lib/fmt.f
require src/lib/time.f

\ Capture every reject's declaration diagnostic from the start; the last
\ section asserts the rendered lines.
DECL-DIAG:PROSE

T-RESET

variable PFB

\ 6. A duplicate field name rejects through the field record (E-TFAM-DUP 7102)
\    and the provisional field entries roll back. hb's own type entries are read
\    first: a declaration reads every pending one before it opens.
STRUCTURE sdpend FIELD a n ;STRUCTURE
TYPE-FIELD:COUNT PFB !
DECL-DIAG:PROSE
s" STRUCTURE dupf FIELD z n FIELD z n ;STRUCTURE" TEST-EVAL:RC 70 T=
s\" error[E-BAD-DECLARATION]: bad structure declaration `dupf`\n" DECL-DIAG:HAS? TTRUE
s" z" s" duplicate field name" DECL-DIAG:CAUSE? TTRUE
s\"   = help: give each field of the structure its own name\n" DECL-DIAG:HAS? TTRUE
TYPE-FIELD:COUNT PFB @ T=                             \ committed field entries retired

\ 6a. Fields of equal schema content leave one schema node: a structure whose
\     field repeats an earlier structure's lays no node for it.
package SDSHARE
private
CAST: >CELL-XT ( n -- [ -- ^n ] )
public
\ The schema nodes laid so far: SCHEMA-REG's SCH-N, read through its record.
: NODES ( -- n )
   s" SCHEMA-REG" BOOT:NAMESPACE-WL XREF-FIND-WL MATCH nullable
      none OF -1 ENDOF
      some OF XREF-LEN-SLOT XREF-CELL@ {: wid:n :}
         s" SCH-N" wid XREF-FIND-WL MATCH nullable
            none OF -1 ENDOF
            some OF XREF-START >CELL-XT execute @ ENDOF
         ;MATCH
      ENDOF
   ;MATCH ;
;package
STRUCTURE sdshk FIELD a n ;STRUCTURE
STRUCTURE sdsh1 FIELD p ^^^sdshk ;STRUCTURE
SDSHARE:NODES PFB !
s" the schema nodes are found" T-LABEL  PFB @ 0 > TTRUE
STRUCTURE sdsh2 FIELD p ^^^sdshk ;STRUCTURE
s" a field of equal schema content lays no node" T-LABEL  SDSHARE:NODES PFB @ T=

\ 7. Grammar / name / arity / type / policy / derive / terminator rejects, each
\    at the offending token with its reason.
DECL-DIAG:PROSE
s" STRUCTURE field ;STRUCTURE" TEST-EVAL:RC 70 T=            \ reserved keyword name
s\" error[E-BAD-DECLARATION]: bad structure declaration `field`\n" DECL-DIAG:HAS? TTRUE
s" field" s" reserved name" DECL-DIAG:CAUSE? TTRUE
s\"   = help: pick another name: a built-in type such as `n` cannot name a family\n" DECL-DIAG:HAS? TTRUE
DECL-DIAG:PROSE
s" STRUCTURE n ;STRUCTURE" TEST-EVAL:RC 70 T=                \ single-letter type name
s\" error[E-BAD-DECLARATION]: bad structure declaration `n`\n" DECL-DIAG:HAS? TTRUE
s" n" s" reserved name" DECL-DIAG:CAUSE? TTRUE
s\"   = help: pick another name: a built-in type such as `n` cannot name a family\n" DECL-DIAG:HAS? TTRUE
DECL-DIAG:PROSE
s" STRUCTURE ptr FIELD x n ;STRUCTURE" TEST-EVAL:RC 70 T=    \ the pointer constructor's tail
s\" error[E-BAD-DECLARATION]: bad structure declaration `ptr`\n" DECL-DIAG:HAS? TTRUE
s" ptr" s" reserved name" DECL-DIAG:CAUSE? TTRUE
s\"   = help: pick another name: a built-in type such as `n` cannot name a family\n" DECL-DIAG:HAS? TTRUE
DECL-DIAG:PROSE
s" STRUCTURE Bad ;STRUCTURE" TEST-EVAL:RC 70 T=              \ upper-case name (case)
s\" error[E-BAD-DECLARATION]: bad structure declaration `Bad`\n" DECL-DIAG:HAS? TTRUE
s" Bad" s" name must be a lowercase family tail" DECL-DIAG:CAUSE? TTRUE
s\"   = help: write the name as a lowercase tail with no package qualifier, as in `point`\n" DECL-DIAG:HAS? TTRUE
DECL-DIAG:PROSE
s" STRUCTURE foo<q,q> ;STRUCTURE" TEST-EVAL:RC 70 T=              \ duplicate parameter
s\" error[E-BAD-DECLARATION]: bad structure declaration `foo<q,q>`\n" DECL-DIAG:HAS? TTRUE
s" foo<q,q>" s" invalid type parameter header" DECL-DIAG:CAUSE? TTRUE
s\"   = help: name each type parameter once in the header, as in `STRUCTURE box<a>` or `STRUCTURE pair<a,b>`\n" DECL-DIAG:HAS? TTRUE
DECL-DIAG:PROSE
s" STRUCTURE foo<a,> ;STRUCTURE" TEST-EVAL:RC 70 T=             \ trailing comma in parameter list
s\" error[E-BAD-DECLARATION]: bad structure declaration `foo<a,>`\n" DECL-DIAG:HAS? TTRUE
s" foo<a,>" s" invalid type parameter header" DECL-DIAG:CAUSE? TTRUE
s\"   = help: name each type parameter once in the header, as in `STRUCTURE box<a>` or `STRUCTURE pair<a,b>`\n" DECL-DIAG:HAS? TTRUE
DECL-DIAG:PROSE
s" STRUCTURE foo FIELD a nope ;STRUCTURE" TEST-EVAL:RC 70 T=  \ unresolved field type
s\" error[E-BAD-DECLARATION]: bad structure declaration `foo`\n" DECL-DIAG:HAS? TTRUE
s" nope" s" unknown type" DECL-DIAG:CAUSE? TTRUE
s\"   = help: name a type declared before this declaration: `n`, `^u8`, a header parameter, a" DECL-DIAG:HAS? TTRUE
DECL-DIAG:PROSE
s" STRUCTURE foo FIELD a Q ;STRUCTURE" TEST-EVAL:RC 70 T=    \ upper-case single-letter type
s\" error[E-BAD-DECLARATION]: bad structure declaration `foo`\n" DECL-DIAG:HAS? TTRUE
s" Q" s" unknown type" DECL-DIAG:CAUSE? TTRUE
s\"   = help: list the parameter in the header, as in `STRUCTURE box<a>`, before a field names it\n" DECL-DIAG:HAS? TTRUE
DECL-DIAG:PROSE
s" STRUCTURE foo FIELD a a ;STRUCTURE" TEST-EVAL:RC 70 T=    \ parameter outside declared arity
s\" error[E-BAD-DECLARATION]: bad structure declaration `foo`\n" DECL-DIAG:HAS? TTRUE
s" a" s" unknown type" DECL-DIAG:CAUSE? TTRUE
s\"   = help: list the parameter in the header, as in `STRUCTURE box<a>`, before a field names it\n" DECL-DIAG:HAS? TTRUE
NEWTYPE qreq
NEWTYPE qres
DECL-DIAG:PROSE
s" STRUCTURE qrollback FIELD handler [ qreq qres ] ;STRUCTURE" TEST-EVAL:RC 70 T=
s\" error[E-BAD-DECLARATION]: bad structure declaration `qrollback`\n" DECL-DIAG:HAS? TTRUE
s" ]" s" the quotation type needs `--` here" DECL-DIAG:CAUSE? TTRUE
s\"   = help: write the quotation type as `[ in -- out ]`\n" DECL-DIAG:HAS? TTRUE
s" STRUCTURE qrollback FIELD handler [ qreq qres -- ] ;STRUCTURE" TEST-EVAL:RC 0 T=
s" QROLLBACK-RT ( [ qreq qres -- ] -- qrollback ) QROLLBACK:MAKE" CHECK-QUIET-CANDIDATE! -1 T=
\ A field, payload or base may point at a quotation; the code a field's
\ pointer reaches runs, and an unclosed quotation is rejected at its `[`.
STRUCTURE sdqptr DERIVE addr FIELD run ^[ n -- n ] ;STRUCTURE
TYPED-VARIABLE SDQ-CODE [ n -- n ]
1 TYPED-BUFFER SDQ-REC sdqptr
: SDQ-RUN ( n -- n )
   [: 3 * ;] SDQ-CODE !
   SDQ-CODE 0 SDQ-REC SDQPTR:RUN !
   0 SDQ-REC SDQPTR:RUN @ @ execute ;
5 SDQ-RUN 15 T=
s" ENUM sdqenum VARIANT one FIELD run ^[ n -- n ] ;VARIANT ;ENUM" TEST-EVAL:RC 0 T=
s" NEWTYPE sdqbase ^[ n -- n ]" TEST-EVAL:RC 0 T=
DECL-DIAG:PROSE
s\" NEWTYPE sdqwrap option<n,\n  n>" TEST-EVAL:RC 70 T=
s" option<n," s" type has too many arguments" DECL-DIAG:CAUSE? TTRUE
s\" NEWTYPE sdqok option<\n  n>" TEST-EVAL:RC 0 T=
DECL-DIAG:PROSE
s" STRUCTURE sdqopen FIELD run ^[ n -- n ;STRUCTURE" TEST-EVAL:RC 70 T=
s" [" s" the quotation type is not closed" DECL-DIAG:CAUSE? TTRUE
\ A quotation's tokens are a signature's: `[` and `]` need no blank beside
\ them, and a rejection stands at the element or application it rejects.
s" STRUCTURE sdqcaret FIELD run ^[n -- n] ;STRUCTURE" TEST-EVAL:RC 0 T=
s" SDQCARET-RT ( ^[ n -- n ] -- sdqcaret ) SDQCARET:MAKE" CHECK-QUIET-CANDIDATE! -1 T=
s" STRUCTURE sdqclose FIELD run [ n -- n] ;STRUCTURE" TEST-EVAL:RC 0 T=
s" SDQCLOSE-RT ( [ n -- n ] -- sdqclose ) SDQCLOSE:MAKE" CHECK-QUIET-CANDIDATE! -1 T=
s" STRUCTURE sdqopt FIELD run option<[ n -- n]> ;STRUCTURE" TEST-EVAL:RC 0 T=
s" SDQOPT-RT ( option<[ n -- n ]> -- sdqopt ) SDQOPT:MAKE" CHECK-QUIET-CANDIDATE! -1 T=
DECL-DIAG:PROSE
s" STRUCTURE rqc FIELD f [ n option<n,n> -- n ] ;STRUCTURE" TEST-EVAL:RC 70 T=
s" option<n,n>" s" type has too many arguments" DECL-DIAG:CAUSE? TTRUE
DECL-DIAG:PROSE
s" STRUCTURE rqm FIELD f [ n , n -- ] ;STRUCTURE" TEST-EVAL:RC 70 T=
s" ," s" malformed type application" DECL-DIAG:CAUSE? TTRUE
DECL-DIAG:PROSE
s" STRUCTURE rqx FIELD f option<n>x ;STRUCTURE" TEST-EVAL:RC 70 T=
s" x" s" unexpected bytes after a whole type" DECL-DIAG:CAUSE? TTRUE
DECL-DIAG:PROSE
s\" STRUCTURE rvk2\n  FIELD f option<n>[ n --\n    n ]\n;STRUCTURE" TEST-EVAL:RC 70 T=
s" [ n --" s" unexpected bytes after a whole type" DECL-DIAG:CAUSE? TTRUE
DECL-DIAG:PROSE
s" STRUCTURE rqe FIELD f option<[ n -- n ],n> ;STRUCTURE" TEST-EVAL:RC 70 T=
s" option<[ n -- n ],n>" s" type has too many arguments" DECL-DIAG:CAUSE? TTRUE
DECL-DIAG:PROSE
s" STRUCTURE foo VARIANT q ;VARIANT ;STRUCTURE" TEST-EVAL:RC 70 T=  \ mixed legacy token
s\" error[E-BAD-DECLARATION]: bad structure declaration `foo`\n" DECL-DIAG:HAS? TTRUE
s" VARIANT" s" unexpected token in structure declaration" DECL-DIAG:CAUSE? TTRUE
s\"   = help: start each clause with `FIELD`, `POLICY`, `DERIVE` or `OPAQUE`, and end with `;STRUCTURE`\n" DECL-DIAG:HAS? TTRUE
DECL-DIAG:PROSE
s" STRUCTURE foo FIELD x n" TEST-EVAL:RC 70 T=               \ missing ;STRUCTURE
s\" error[E-BAD-DECLARATION]: bad structure declaration `foo`\n" DECL-DIAG:HAS? TTRUE
s" foo" s" missing ;STRUCTURE" DECL-DIAG:CAUSE? TTRUE
s\"   = help: end the declaration with `;STRUCTURE` after its last field\n" DECL-DIAG:HAS? TTRUE
DECL-DIAG:PROSE
s" STRUCTURE foo POLICY nope FIELD x n ;STRUCTURE" TEST-EVAL:RC 70 T= \ unknown layout policy
s\" error[E-BAD-DECLARATION]: bad structure declaration `foo`\n" DECL-DIAG:HAS? TTRUE
s" nope" s" unknown layout policy" DECL-DIAG:CAUSE? TTRUE
DECL-DIAG:PROSE
s" STRUCTURE foo DERIVE nope FIELD x n ;STRUCTURE" TEST-EVAL:RC 70 T= \ unknown derive feature
s\" error[E-BAD-DECLARATION]: bad structure declaration `foo`\n" DECL-DIAG:HAS? TTRUE
s" nope" s" unknown derive feature" DECL-DIAG:CAUSE? TTRUE
s\"   = help: name `eq`, `hash`, `addr` or `init` after `DERIVE`\n" DECL-DIAG:HAS? TTRUE
DECL-DIAG:PROSE
s" STRUCTURE kp DERIVE eq hash FIELD a n ;STRUCTURE" TEST-EVAL:RC 70 T= \ one feature per DERIVE
s\" error[E-BAD-DECLARATION]: bad structure declaration `kp`\n" DECL-DIAG:HAS? TTRUE
s" hash" s" one feature per `DERIVE`" DECL-DIAG:CAUSE? TTRUE

\ A throw out of the text that opened a BEGIN-STRUCTURE abandons it, so the next
\ text opens its own; a text that ends with one still open rejects it.
s" BEGIN-STRUCTURE P NO-SUCH-WORD" TEST-EVAL:RC 70 T=
s" BEGIN-STRUCTURE Q END-STRUCTURE" TEST-EVAL:RC 0 T=
s" BEGIN-STRUCTURE R" TEST-EVAL:RC 70 T=

\ An effect reads the token `ptr` ahead of any family, so the tail is reserved
\ ahead of the global `ptr` family's duplicate check (7102), and a package may
\ not shadow it as it may shadow any other global family.
package SDPTR
DECL-DIAG:PROSE
s" STRUCTURE ptr FIELD x n ;STRUCTURE" TEST-EVAL:RC 70 T=
s\" error[E-BAD-DECLARATION]: bad structure declaration `ptr`\n" DECL-DIAG:HAS? TTRUE
s" ptr" s" reserved name" DECL-DIAG:CAUSE? TTRUE
s\"   = help: pick another name: a built-in type such as `n` cannot name a family\n" DECL-DIAG:HAS? TTRUE
;package

\ 8. A duplicate family name rejects (E-TFAM-DUP 7102 from TFAM-DECL).
s" STRUCTURE twice FIELD x n ;STRUCTURE" evaluate-closed
DECL-DIAG:PROSE
s" STRUCTURE twice FIELD x n ;STRUCTURE" TEST-EVAL:RC 70 T=
s\" error[E-BAD-DECLARATION]: bad structure declaration `twice`\n" DECL-DIAG:HAS? TTRUE
s" twice" s" duplicate family" DECL-DIAG:CAUSE? TTRUE
s\"   = help: rename the family: this package already declares a family with this name\n" DECL-DIAG:HAS? TTRUE

\ 10. A public STRUCTURE with fields generates a sealed MAKE/UNMAKE ctor package;
\     MAKE then UNMAKE round-trips the fields bit-identically in declaration order.
s" STRUCTURE tri FIELD a n FIELD b n FIELD c n ;STRUCTURE" evaluate-closed
: TRIRT ( n n n -- n n n ) TRI:MAKE TRI:UNMAKE ;      \ callable sealed ctor words
11 22 33 TRIRT 33 T= 22 T= 11 T=                      \ declaration order + values round-trip bit-identically

\ 11. MAKE/UNMAKE are exact type inverses across a generic, cell and byte field
\     mix at a concrete instantiation (a = n).
s" STRUCTURE abc<a> FIELD p a FIELD k n FIELD c char ;STRUCTURE" evaluate-closed
s" ABCRT ( n n char -- n n char ) ABC:MAKE ABC:UNMAKE" CHECK-QUIET-CANDIDATE! -1 T=
\ a generic-only structure round-trips its parameter at a concrete instantiation.
s" STRUCTURE gp<a> FIELD v a ;STRUCTURE" evaluate-closed
: GPRT ( n -- n ) GP:MAKE GP:UNMAKE ;
42 GPRT 42 T=

\ The STRUCTURE parser consumes the shared declaration alphabet. A maximum-arity
\ declaration accepts g and z while f/n/r stay scalar fields.
s" STRUCTURE sdmap<a,b,c,d,e,g,h,i,j,k,l,m,o,p,q,s,t,u,v,w,x,y,z> FIELD p00 a FIELD p01 b FIELD p02 c FIELD p03 d FIELD p04 e FIELD p05 g FIELD flag f FIELD integer n FIELD real r FIELD last z ;STRUCTURE" evaluate-closed
s" SDMAPRT ( n n n n n n bool n r char -- n n n n n n bool n r char ) SDMAP:MAKE SDMAP:UNMAKE" CHECK-QUIET-CANDIDATE! -1 T=
s" SDMAPBAD ( n n n n n bool n n r char -- n n n n n bool n n r char ) SDMAP:MAKE SDMAP:UNMAKE" CHECK-QUIET-CANDIDATE! 0 T=

\ 12. Only a structure with fields gets a ctor package (SD-MAKEABLE?): a zero-field
\     family declares, and its MAKE is an unknown word (0).
DECL-DIAG:PROSE
s" STRUCTURE badf FIELD z n FIELD z n ;STRUCTURE" TEST-EVAL:RC 70 T=  \ duplicate field rejects
s\" error[E-BAD-DECLARATION]: bad structure declaration `badf`\n" DECL-DIAG:HAS? TTRUE
s" z" s" duplicate field name" DECL-DIAG:CAUSE? TTRUE
s\"   = help: give each field of the structure its own name\n" DECL-DIAG:HAS? TTRUE
s" STRUCTURE opaque ;STRUCTURE" evaluate-closed                  \ zero-field opaque one-cell family (docs/forth.md "Structures And Enums")
s" SDOPQMK ( -- opaque ) OPAQUE:MAKE" CHECK-QUIET-CANDIDATE! 0 T=
s" SDOPQLD ( ^opaque -- opaque ) @" CHECK-QUIET-CANDIDATE! -1 T=   \ its one cell loads

\ 13. A PRIVATE structure with fields generates FAMILY-MAKE/FAMILY-UNMAKE
\     (src/core/type-family.f TF-CTOR-PRIV$) into the declaring package's
\     private wordlist; a public family gets FAMILY:MAKE in its global ctor
\     namespace. A colon name cannot land in a private wordlist: the engine
\     routes a qualified definition to the namespace's public wid, and the
\     checker records a single-colon name as the package's public symbol.
package SDPRIVTEST
private
STRUCTURE sdpkw DERIVE addr FIELD export n FIELD i n ;STRUCTURE   \ private accessors SDPKW-EXPORT, SDPKW-I
STRUCTURE hidden FIELD x n FIELD y n ;STRUCTURE
: HRT ( n n -- n n ) HIDDEN-MAKE HIDDEN-UNMAKE ;      \ callable from the owning package
: HAFTER ( -- n ) 7 ;                                 \ the package still defines privately
public
: HGO ( n n -- n n ) HRT ;
: HTAIL ( -- n ) HAFTER ;
;package
11 22 SDPRIVTEST:HGO 22 T= 11 T=                      \ declaration order + values round-trip
SDPRIVTEST:HTAIL 7 T=                                 \ generation did not seal the private wordlist

\ A second package and the global scope cannot resolve them: the probe is rejected
\ as an undefined word (0). Contrasts: the same probe certifies inside
\ the declaring package, and case 10's public family certifies from every scope.
package SDPRIVTEST
private
s" SDPI ( n n -- n n ) HIDDEN-MAKE HIDDEN-UNMAKE" CHECK-QUIET-CANDIDATE! -1 T=
public
;package
package SDPRIVOTHER
private
s" SDPO ( n n -- n n ) HIDDEN-MAKE HIDDEN-UNMAKE" CHECK-QUIET-CANDIDATE! 0 T=
s" SDPT ( n n n -- n n n ) TRI:MAKE TRI:UNMAKE" CHECK-QUIET-CANDIDATE! -1 T=
public
;package
s" SDPG ( n n -- n n ) HIDDEN-MAKE HIDDEN-UNMAKE" CHECK-QUIET-CANDIDATE! 0 T=
s" SDPGT ( n n n -- n n n ) TRI:MAKE TRI:UNMAKE" CHECK-QUIET-CANDIDATE! -1 T=

\ While its package is open, a private product's MAKE and UNMAKE reject undefine
\ by name, E-CTOR-PROTECTED; a word only sharing their prefix does not.
package SDPRIVTEST
private
DECL-DIAG:PROSE
s" undefine HIDDEN-MAKE" TEST-EVAL:RC 70 T=
s" error[E-CTOR-PROTECTED]: `HIDDEN-MAKE`" DECL-DIAG:HAS? TTRUE
DECL-DIAG:PROSE
s" undefine HIDDEN-UNMAKE" TEST-EVAL:RC 70 T=
s" error[E-CTOR-PROTECTED]: `HIDDEN-UNMAKE`" DECL-DIAG:HAS? TTRUE
: HIDDEN-SIZE ( -- n ) 3 ;                            \ the family tail, a member nobody generates
HIDDEN-SIZE 3 T=
s" undefine HIDDEN-SIZE" TEST-EVAL:RC 0 T=            \ so it is the package's own word
public
;package

\ A private SUM generates its variants' words into the declaring package's
\ private wordlist; COLOUR-MAKE, a product's member spelling no variant of colour
\ names, stays the package's own.
package SDPRIVSUM
private
SUMTYPE colour VARIANT red ;VARIANT VARIANT green ;VARIANT ;SUMTYPE
: COLOUR-MAKE ( -- n ) 6 ;
COLOUR-MAKE 6 T=
s" undefine COLOUR-MAKE" TEST-EVAL:RC 0 T=
STRUCTURE veil ;STRUCTURE                           \ an opaque product publishes no member pair
: VEIL-MAKE ( -- n ) 4 ;
VEIL-MAKE 4 T=
s" undefine VEIL-MAKE" TEST-EVAL:RC 0 T=
public
;package

\ A public family in part A:B has its constructor package in the part A:B-F of
\ A: its words are B-F:TAIL inside A and its parts, and nothing outside A
\ reaches them, A:B-F:TAIL included.
package SDPARTFAM
package BB
public
STRUCTURE inner FIELD x n ;STRUCTURE
private
;package
: AGO ( n -- n ) BB-INNER:MAKE BB-INNER:UNMAKE ;
package CC
public
: CGO ( n -- n ) BB-INNER:MAKE BB-INNER:UNMAKE ;
private
;package
public
: GO ( n -- n ) AGO ;
: PART-GO ( n -- n ) CC:CGO ;
;package
4 SDPARTFAM:GO 4 T=
4 SDPARTFAM:PART-GO 4 T=
s" 4 BB-INNER:MAKE" TEST-EVAL:RC 70 T=
s" 4 SDPARTFAM:BB-INNER:MAKE" TEST-EVAL:RC 70 T=

\ A public family whose field has the part's type derives eq through the part's
\ family's EQ.
package SDPARTEQ
package BB
public
STRUCTURE inner DERIVE eq FIELD x n ;STRUCTURE
private
;package
public
STRUCTURE outer DERIVE eq FIELD i BB:inner ;STRUCTURE
: SAME? ( n n -- bool )
   swap BB-INNER:MAKE SDPARTEQ-OUTER:MAKE
   swap BB-INNER:MAKE SDPARTEQ-OUTER:MAKE  SDPARTEQ-OUTER:EQ ;
;package
4 4 SDPARTEQ:SAME? TTRUE
4 5 SDPARTEQ:SAME? TFALSE

\ A part's constructor package is judged by the part's entry, not by a sealed
\ top-level package of the same name: BODY-ITEMS is an engine package.
package SDPARTSEAL
package BODY
public
STRUCTURE items FIELD x n ;STRUCTURE
private
;package
public
: GO ( n -- n ) BODY-ITEMS:MAKE BODY-ITEMS:UNMAKE ;
;package
6 SDPARTSEAL:GO 6 T=

\ Neither a top-level package nor a part of a public family's top package may
\ bear the family's constructor package name; whichever comes second is rejected.
package SDRESA
package SDRESA-PT ;package
public
DECL-DIAG:PROSE
s" STRUCTURE pt FIELD x n ;STRUCTURE" TEST-EVAL:RC 70 T=
s" pt" s" a part of this package already bears its constructor package's name" DECL-DIAG:CAUSE? TTRUE
private
;package
package SDRESB
public
STRUCTURE pt FIELD x n ;STRUCTURE
private
;package
\ A part opens only in the text that opens its package.
DECL-DIAG:PROSE
s" package SDRESB package SDRESB-PT ;package ;package" TEST-EVAL:RC 70 T=
s" error[E-CTOR-PROTECTED]: `SDRESB:SDRESB-PT` bears the name of the constructor package of the family `sdresb:pt`" DECL-DIAG:HAS? TTRUE
s" as `package SDRESB-PT-WORDS`" DECL-DIAG:HAS? TTRUE
s" SDRESB-PT" s" constructor package" DECL-DIAG:CAUSE? TTRUE
package SDRESC
package BB-INNER ;package
package BB
public
DECL-DIAG:PROSE
s" STRUCTURE inner FIELD x n ;STRUCTURE" TEST-EVAL:RC 70 T=
s" inner" s" a part of this package already bears its constructor package's name" DECL-DIAG:CAUSE? TTRUE
private
;package
;package
package SDRESH-PT ;package
package SDRESH
public
DECL-DIAG:PROSE
s" STRUCTURE pt FIELD x n ;STRUCTURE" TEST-EVAL:RC 70 T=
s" pt" s" a package already bears its constructor package's name" DECL-DIAG:CAUSE? TTRUE
s" = word: SDRESH-PT" DECL-DIAG:HAS? TTRUE
s" = help: rename this family or that package" DECL-DIAG:HAS? TTRUE
private
;package
: SDRESJ-PT:HELLO ( -- n ) 1 ;
package SDRESJ
public
DECL-DIAG:PROSE
s" STRUCTURE pt FIELD x n ;STRUCTURE" TEST-EVAL:RC 70 T=
s" pt" s" a package already bears its constructor package's name" DECL-DIAG:CAUSE? TTRUE
private
;package
package SDRESI
public
STRUCTURE pt FIELD x n ;STRUCTURE
private
;package
DECL-DIAG:PROSE
s" package SDRESI-PT ;package" TEST-EVAL:RC 70 T=
s" error[E-CTOR-PROTECTED]: `SDRESI-PT` bears the name of the constructor package of the family `sdresi:pt`" DECL-DIAG:HAS? TTRUE
s" SDRESI-PT" s" constructor package" DECL-DIAG:CAUSE? TTRUE
\ A SUMTYPE before it leaves no name the STRUCTURE's rejection reads.
package SDRESG
package SDRESG-PT ;package
public
SUMTYPE stale VARIANT one n ;VARIANT ;SUMTYPE
DECL-DIAG:PROSE
s" STRUCTURE pt FIELD x n ;STRUCTURE" TEST-EVAL:RC 70 T=
s" pt" s" a part of this package already bears its constructor package's name" DECL-DIAG:CAUSE? TTRUE
s" = word:" DECL-DIAG:HAS? TFALSE
private
;package
\ A part named as its package: its family's constructor package `SDRESE:SDRESE-PT`
\ and the package's own family's `SDRESE-PT` share a name, in either order.
package SDRESE
package SDRESE
public
STRUCTURE pt FIELD y n FIELD z n ;STRUCTURE
private
;package
public
DECL-DIAG:PROSE
s" STRUCTURE pt FIELD x n ;STRUCTURE" TEST-EVAL:RC 70 T=
s" pt" s" a family of a part of this package already makes a constructor package of this name" DECL-DIAG:CAUSE? TTRUE
private
;package
package SDRESF
public
STRUCTURE pt FIELD x n ;STRUCTURE
private
package SDRESF
public
DECL-DIAG:PROSE
s" STRUCTURE pt FIELD y n FIELD z n ;STRUCTURE" TEST-EVAL:RC 70 T=
s" pt" s" a family of the enclosing package already makes a constructor package of this name" DECL-DIAG:CAUSE? TTRUE
private
;package
;package
\ A part family's constructor package is protected as a top-level one is.
package SDRESD
package BB
public
STRUCTURE inner FIELD x n ;STRUCTURE
private
;package
DECL-DIAG:PROSE
s" : BB-INNER:EXTRA ( -- ) ;" TEST-EVAL:RC 70 T=
s" error[E-CTOR-PROTECTED]: `BB-INNER:EXTRA`" DECL-DIAG:HAS? TTRUE
DECL-DIAG:PROSE
s" undefine BB-INNER:MAKE" TEST-EVAL:RC 70 T=
s" error[E-CTOR-PROTECTED]: `BB-INNER:MAKE`" DECL-DIAG:HAS? TTRUE
;package
DECL-DIAG:PROSE
s" package SDRESD package BB-INNER ;package ;package" TEST-EVAL:RC 70 T=
s" error[E-CTOR-PROTECTED]: `SDRESD:BB-INNER`" DECL-DIAG:HAS? TTRUE
s" BB-INNER" s" constructor package" DECL-DIAG:CAUSE? TTRUE

\ Another package's own part of a constructor package's name is that part: its
\ words are no constructor package's.
package SDRESZ
package SDRESB-PT ;package
s" : SDRESB-PT:Q ( -- n ) 1 ;" TEST-EVAL:RC 0 T=
;package

\ 14. A rejected PRIVATE declaration rolls back its field entries and its words: the
\     same name declares again in the package.
package SDPRIVROLL
private
TYPE-FIELD:COUNT PFB !
DECL-DIAG:PROSE
s" STRUCTURE roll FIELD z n FIELD z n ;STRUCTURE" TEST-EVAL:RC 70 T=
s\" error[E-BAD-DECLARATION]: bad structure declaration `roll`\n" DECL-DIAG:HAS? TTRUE
s" z" s" duplicate field name" DECL-DIAG:CAUSE? TTRUE
s\"   = help: give each field of the structure its own name\n" DECL-DIAG:HAS? TTRUE
TYPE-FIELD:COUNT PFB @ T=                             \ committed field entries retired
STRUCTURE roll FIELD z n ;STRUCTURE                 \ the name is free again
: RRT ( n -- n ) ROLL-MAKE ROLL-UNMAKE ;
public
: RGO ( n -- n ) RRT ;
;package
9 SDPRIVROLL:RGO 9 T=                                 \ the re-declaration generated working words

\ A field in a part `A:B` names A's private family bare, as a word there calls
\ A's private words.
package SDPARENT
private
STRUCTURE sdinner FIELD x n ;STRUCTURE
package SDPART
s" STRUCTURE sdouter FIELD y sdinner ;STRUCTURE" TEST-EVAL:RC 0 T=
s" : SDPGET ( n -- n ) SDINNER-MAKE SDOUTER-MAKE SDOUTER-UNMAKE SDINNER-UNMAKE ; 5 SDPGET"
TEST-EVAL:N 5 T=
;package
;package

\ Reject diagnostics. STRUCTURE prints its rejection through package REJECTION;
\ the assertions read the bytes captured through REJECTION:CAPTURE /
\ REJECTION:BUFFER$. This proves the channel, not a check-tool run. Each
\ case asserts the header line, the token line and the help line.

\ one case per reject reason this suite pins, each rendering family + token +
\ reason and stopping the load with status 70.
DECL-DIAG:PROSE
s" STRUCTURE Sdgcase ;STRUCTURE" TEST-EVAL:RC 70 T=
s\" error[E-BAD-DECLARATION]: bad structure declaration `Sdgcase`\n" DECL-DIAG:HAS? TTRUE
s" Sdgcase" s" name must be a lowercase family tail" DECL-DIAG:CAUSE? TTRUE
s\"   = help: write the name as a lowercase tail with no package qualifier, as in `point`\n" DECL-DIAG:HAS? TTRUE

DECL-DIAG:PROSE
s" STRUCTURE n ;STRUCTURE" TEST-EVAL:RC 70 T=
s\" error[E-BAD-DECLARATION]: bad structure declaration `n`\n" DECL-DIAG:HAS? TTRUE
s" n" s" reserved name" DECL-DIAG:CAUSE? TTRUE
s\"   = help: pick another name: a built-in type such as `n` cannot name a family\n" DECL-DIAG:HAS? TTRUE

DECL-DIAG:PROSE
s" STRUCTURE sdgdup FIELD z n FIELD z n ;STRUCTURE" TEST-EVAL:RC 70 T=
s\" error[E-BAD-DECLARATION]: bad structure declaration `sdgdup`\n" DECL-DIAG:HAS? TTRUE
s" z" s" duplicate field name" DECL-DIAG:CAUSE? TTRUE
s\"   = help: give each field of the structure its own name\n" DECL-DIAG:HAS? TTRUE

DECL-DIAG:PROSE
s" STRUCTURE sdgar<q,q> ;STRUCTURE" TEST-EVAL:RC 70 T=
s\" error[E-BAD-DECLARATION]: bad structure declaration `sdgar<q,q>`\n" DECL-DIAG:HAS? TTRUE
s" sdgar<q,q>" s" invalid type parameter header" DECL-DIAG:CAUSE? TTRUE
s\"   = help: name each type parameter once in the header, as in `STRUCTURE box<a>` or `STRUCTURE pair<a,b>`\n" DECL-DIAG:HAS? TTRUE

DECL-DIAG:PROSE
s" STRUCTURE sdgbad FIELD a nosuchtype ;STRUCTURE" TEST-EVAL:RC 70 T=
s\" error[E-BAD-DECLARATION]: bad structure declaration `sdgbad`\n" DECL-DIAG:HAS? TTRUE
s" nosuchtype" s" unknown type" DECL-DIAG:CAUSE? TTRUE
s\"   = help: name a type declared before this declaration: `n`, `^u8`, a header parameter, a" DECL-DIAG:HAS? TTRUE

\ inside an application the record stands at the argument it judges.
DECL-DIAG:PROSE
s" STRUCTURE sdgu<a> FIELD x option<b> ;STRUCTURE" TEST-EVAL:RC 70 T=
s\" error[E-BAD-DECLARATION]: bad structure declaration `sdgu`\n" DECL-DIAG:HAS? TTRUE
s" b" s" unknown type" DECL-DIAG:CAUSE? TTRUE
s\"   = help: list the parameter in the header, as in `STRUCTURE box<a>`, before a field names it\n" DECL-DIAG:HAS? TTRUE

\ A pointer field is spelled ^T: `ptr` is an unknown type.
DECL-DIAG:PROSE
s" STRUCTURE sdgptr FIELD a ptr u8 ;STRUCTURE" TEST-EVAL:RC 70 T=
s\" error[E-BAD-DECLARATION]: bad structure declaration `sdgptr`\n" DECL-DIAG:HAS? TTRUE
s" ptr" s" unknown type" DECL-DIAG:CAUSE? TTRUE
s\"   = help: spell a pointer `^T`, `^` joined to the type it points at, as in `FIELD next ^node`\n" DECL-DIAG:HAS? TTRUE

DECL-DIAG:PROSE
s" STRUCTURE sdgpol POLICY nosuch ;STRUCTURE" TEST-EVAL:RC 70 T=
s\" error[E-BAD-DECLARATION]: bad structure declaration `sdgpol`\n" DECL-DIAG:HAS? TTRUE
s" nosuch" s" unknown layout policy" DECL-DIAG:CAUSE? TTRUE

DECL-DIAG:PROSE
s" STRUCTURE sdgdrv DERIVE nosuch ;STRUCTURE" TEST-EVAL:RC 70 T=
s\" error[E-BAD-DECLARATION]: bad structure declaration `sdgdrv`\n" DECL-DIAG:HAS? TTRUE
s" nosuch" s" unknown derive feature" DECL-DIAG:CAUSE? TTRUE
s\"   = help: name `eq`, `hash`, `addr` or `init` after `DERIVE`\n" DECL-DIAG:HAS? TTRUE

DECL-DIAG:PROSE
s" STRUCTURE sdgtag DERIVE tag FIELD a n ;STRUCTURE" TEST-EVAL:RC 70 T=
s\" error[E-BAD-DECLARATION]: bad structure declaration `sdgtag`\n" DECL-DIAG:HAS? TTRUE
s" tag" s" derive tag requires an enum" DECL-DIAG:CAUSE? TTRUE

DECL-DIAG:PROSE
s" STRUCTURE sdgname DERIVE name FIELD a n ;STRUCTURE" TEST-EVAL:RC 70 T=
s\" error[E-BAD-DECLARATION]: bad structure declaration `sdgname`\n" DECL-DIAG:HAS? TTRUE
s" name" s" derive name requires an enum" DECL-DIAG:CAUSE? TTRUE

DECL-DIAG:PROSE
s" STRUCTURE sdgstray VARIANT ;STRUCTURE" TEST-EVAL:RC 70 T=
s\" error[E-BAD-DECLARATION]: bad structure declaration `sdgstray`\n" DECL-DIAG:HAS? TTRUE
s" VARIANT" s" unexpected token in structure declaration" DECL-DIAG:CAUSE? TTRUE
s\"   = help: start each clause with `FIELD`, `POLICY`, `DERIVE` or `OPAQUE`, and end with `;STRUCTURE`\n" DECL-DIAG:HAS? TTRUE

DECL-DIAG:PROSE
s" STRUCTURE sdgfn FIELD make n ;STRUCTURE" TEST-EVAL:RC 70 T=
s\" error[E-BAD-DECLARATION]: bad structure declaration `sdgfn`\n" DECL-DIAG:HAS? TTRUE
s" make" s" reserved field name" DECL-DIAG:CAUSE? TTRUE

\ TFAM:FIELD-NAME-BAD? answers, in any case, for the names a field may not take.
s" make" TFAM:FIELD-NAME-BAD? TTRUE
s" ENCODE" TFAM:FIELD-NAME-BAD? TTRUE
s" Variant" TFAM:FIELD-NAME-BAD? TTRUE
s" width" TFAM:FIELD-NAME-BAD? TFALSE
s" WIDTH" TFAM:FIELD-NAME-BAD? TFALSE

\ TFAM:ADDR-FIELD-NAME-BAD? adds the tails DERIVE addr generates for any field.
s" at" TFAM:ADDR-FIELD-NAME-BAD? TTRUE
s" BYTES" TFAM:ADDR-FIELD-NAME-BAD? TTRUE
s" cells" TFAM:ADDR-FIELD-NAME-BAD? TTRUE
s" make" TFAM:ADDR-FIELD-NAME-BAD? TTRUE
s" width" TFAM:ADDR-FIELD-NAME-BAD? TFALSE

\ a terminator that never arrives anchors on the family.
DECL-DIAG:PROSE
s" STRUCTURE sdgnoend FIELD a n" TEST-EVAL:RC 70 T=
s\" error[E-BAD-DECLARATION]: bad structure declaration `sdgnoend`\n" DECL-DIAG:HAS? TTRUE
s" sdgnoend" s" missing ;STRUCTURE" DECL-DIAG:CAUSE? TTRUE
s\"   = help: end the declaration with `;STRUCTURE` after its last field\n" DECL-DIAG:HAS? TTRUE

\ A self-referential field is rejected during type resolution, before a width
\ query can enter the unfinished family.
DECL-DIAG:PROSE
s" STRUCTURE sdgself FIELD selffld sdgself ;STRUCTURE" TEST-EVAL:RC 70 T=
s\" error[E-BAD-DECLARATION]: bad structure declaration `sdgself`\n" DECL-DIAG:HAS? TTRUE
s" sdgself" s" type cannot recursively name its owner" DECL-DIAG:CAUSE? TTRUE
s\"   = help: name the structure being declared only beneath `^`, as in `FIELD next ^node`\n" DECL-DIAG:HAS? TTRUE

\ no family leaks from one declaration into the next: a declaration that fails
\ before its own name is read reports an empty family, not sdgself.
DECL-DIAG:PROSE
s" STRUCTURE" TEST-EVAL:RC 70 T=
s\" error[E-BAD-DECLARATION]: bad structure declaration\n" DECL-DIAG:HAS? TTRUE
s" " s" missing name" DECL-DIAG:CAUSE? TTRUE
s\"   = help: write the family name after `STRUCTURE`, as in `STRUCTURE point`\n" DECL-DIAG:HAS? TTRUE
s" sdgself" DECL-DIAG:HAS? TFALSE

\ A type parameter used in two kinds is rejected at its later use.
DECL-DIAG:PROSE
s" STRUCTURE sdgkind<a,q> FIELD v read-view<a,q,n> FIELD x a ;STRUCTURE" TEST-EVAL:RC 70 T=
DECL-DIAG:TEXT$ s" error[" STR:COUNT-SUB 1 T=
s\" error[E-BAD-DECLARATION]: bad structure declaration `sdgkind`\n" DECL-DIAG:HAS? TTRUE
s" a" s" `a` is a value type here, but field `v` uses it as a scope" DECL-DIAG:CAUSE? TTRUE
s\"   = help: give each kind its own header parameter, as in `STRUCTURE box<a,p,q>` with `FIELD x a` and `FIELD v read-view<p,q,n>`\n" DECL-DIAG:HAS? TTRUE
DECL-DIAG:PROSE
s" STRUCTURE sdgkind<a,q> FIELD x a FIELD v read-view<a,q,n> ;STRUCTURE" TEST-EVAL:RC 70 T=
DECL-DIAG:TEXT$ s" error[" STR:COUNT-SUB 1 T=
s\" error[E-BAD-DECLARATION]: bad structure declaration `sdgkind`\n" DECL-DIAG:HAS? TTRUE
s" a" s" `a` is a scope here, but field `x` uses it as a value type" DECL-DIAG:CAUSE? TTRUE
DECL-DIAG:TEXT$ s\" = evaluated: STRUCTURE sdgkind<a,q> FIELD x a FIELD v read-view<a,q,n> ;STRUCTURE\n                                                                ^" REJECTION-TEXT:HAS? TTRUE
s\"   = help: give each kind its own header parameter, as in `STRUCTURE box<a,p,q>` with `FIELD x a` and `FIELD v read-view<p,q,n>`\n" DECL-DIAG:HAS? TTRUE
DECL-DIAG:PROSE
s" STRUCTURE sdgtype<a,q> FIELD x a FIELD w read-view<q,q,a> ;STRUCTURE" TEST-EVAL:RC 70 T=
DECL-DIAG:TEXT$ s" error[" STR:COUNT-SUB 1 T=
s\" error[E-BAD-DECLARATION]: bad structure declaration `sdgtype`\n" DECL-DIAG:HAS? TTRUE
s" a" s" `a` is an element type here, but field `x` uses it as a value type" DECL-DIAG:CAUSE? TTRUE
s\"   = help: give each kind its own header parameter, as in `STRUCTURE box<a,p,q>` with `FIELD x a` and `FIELD v read-view<p,q,n>`\n" DECL-DIAG:HAS? TTRUE
\ The label carries a 255-byte field name, the longest a name may be, whole.
DECL-DIAG:PROSE
s" STRUCTURE sdglong<a,q> FIELD fffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffff a FIELD v read-view<a,q,n> ;STRUCTURE" TEST-EVAL:RC 70 T=
s" a" s" `a` is a scope here, but field `fffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffff` uses it as a value type" DECL-DIAG:CAUSE? TTRUE
DECL-DIAG:PROSE
s" STRUCTURE sdgheld<a,q> FIELD p ^a FIELD w read-view<a,q,n> ;STRUCTURE" TEST-EVAL:RC 70 T=
DECL-DIAG:TEXT$ s" error[" STR:COUNT-SUB 1 T=
s\" error[E-BAD-DECLARATION]: bad structure declaration `sdgheld`\n" DECL-DIAG:HAS? TTRUE
s" a" s" `a` is a scope here, but field `p` uses it as a pointee or quotation element" DECL-DIAG:CAUSE? TTRUE
s\"   = help: give each kind its own header parameter, as in `STRUCTURE box<a,p,q>` with `FIELD x a` and `FIELD v read-view<p,q,n>`\n" DECL-DIAG:HAS? TTRUE
s" STRUCTURE sdgok<a,q> FIELD p ^a FIELD w read-view<q,q,a> ;STRUCTURE" TEST-EVAL:RC 0 T=
DECL-DIAG:PROSE
s" STRUCTURE sdgptee<a,q> FIELD w read-view<a,q,n> FIELD p ^a ;STRUCTURE" TEST-EVAL:RC 70 T=
DECL-DIAG:TEXT$ s" error[" STR:COUNT-SUB 1 T=
s" a" s" `a` is a pointee or quotation element here, but field `w` uses it as a scope" DECL-DIAG:CAUSE? TTRUE
\ A pointer reaches the declared family through another family's arguments.
DECL-DIAG:PROSE
s" STRUCTURE sdgnest<q> FIELD next ^option<sdgnest<n>> FIELD w read-view<q,q,n> ;STRUCTURE" TEST-EVAL:RC 70 T=
DECL-DIAG:TEXT$ s" error[" STR:COUNT-SUB 1 T=
s\" error[E-BAD-DECLARATION]: bad structure declaration `sdgnest`\n" DECL-DIAG:HAS? TTRUE
s" sdgnest" s" a pointer cannot reach `sdgnest`, which takes a scope or region" DECL-DIAG:CAUSE? TTRUE
s\"   = help: keep the view out of the family a pointer reaches, as in `STRUCTURE node<a>` with `FIELD next ^node<a>`, and `STRUCTURE walk<a,p,q>` with `FIELD at ^node<a>` and `FIELD w read-view<p,q,n>`\n" DECL-DIAG:HAS? TTRUE
\ A pointer at a family with a scope or region parameter is rejected at its
\ name, the declared family included, whether the parameter comes before or after.
DECL-DIAG:PROSE
s" STRUCTURE sdgprv<p,q> FIELD x ^read-view<p,q,n> ;STRUCTURE" TEST-EVAL:RC 70 T=
DECL-DIAG:TEXT$ s" error[" STR:COUNT-SUB 1 T=
s\" error[E-BAD-DECLARATION]: bad structure declaration `sdgprv`\n" DECL-DIAG:HAS? TTRUE
s" read-view" s" a pointer cannot reach `read-view`, which takes a scope or region" DECL-DIAG:CAUSE? TTRUE
s\"   = help: hold the view in the field itself, as in `STRUCTURE box<p,q>` with `FIELD x read-view<p,q,n>`\n" DECL-DIAG:HAS? TTRUE
DECL-DIAG:PROSE
s" STRUCTURE sdgparg<p,q> FIELD x SPAN:span<^read-view<p,q,n>> ;STRUCTURE" TEST-EVAL:RC 70 T=
DECL-DIAG:TEXT$ s" error[" STR:COUNT-SUB 1 T=
s\" error[E-BAD-DECLARATION]: bad structure declaration `sdgparg`\n" DECL-DIAG:HAS? TTRUE
s" read-view" s" a pointer cannot reach `read-view`, which takes a scope or region" DECL-DIAG:CAUSE? TTRUE
s\"   = help: hold the view in the field itself, as in `STRUCTURE box<p,q>` with `FIELD x read-view<p,q,n>`\n" DECL-DIAG:HAS? TTRUE
DECL-DIAG:PROSE
s" STRUCTURE sdgnode<q> FIELD next ^sdgnode<n> FIELD w read-view<q,q,n> ;STRUCTURE" TEST-EVAL:RC 70 T=
DECL-DIAG:TEXT$ s" error[" STR:COUNT-SUB 1 T=
s\" error[E-BAD-DECLARATION]: bad structure declaration `sdgnode`\n" DECL-DIAG:HAS? TTRUE
s" sdgnode" s" a pointer cannot reach `sdgnode`, which takes a scope or region" DECL-DIAG:CAUSE? TTRUE
DECL-DIAG:TEXT$ s\" = evaluated: STRUCTURE sdgnode<q> FIELD next ^sdgnode<n> FIELD w read-view<q,q,n> ;STRUCTURE\n                                              ^^^^^^^" REJECTION-TEXT:HAS? TTRUE
s\"   = help: keep the view out of the family a pointer reaches, as in `STRUCTURE node<a>` with `FIELD next ^node<a>`, and `STRUCTURE walk<a,p,q>` with `FIELD at ^node<a>` and `FIELD w read-view<p,q,n>`\n" DECL-DIAG:HAS? TTRUE
DECL-DIAG:PROSE
s" STRUCTURE sdgnodeq<a,q> FIELD next ^sdgnodeq<a,q> FIELD w read-view<q,q,a> ;STRUCTURE" TEST-EVAL:RC 70 T=
DECL-DIAG:TEXT$ s" error[" STR:COUNT-SUB 1 T=
s\" error[E-BAD-DECLARATION]: bad structure declaration `sdgnodeq`\n" DECL-DIAG:HAS? TTRUE
s" sdgnodeq" s" a pointer cannot reach `sdgnodeq`, which takes a scope or region" DECL-DIAG:CAUSE? TTRUE
DECL-DIAG:TEXT$ s\" = evaluated: STRUCTURE sdgnodeq<a,q> FIELD next ^sdgnodeq<a,q> FIELD w read-view<q,q,a> ;STRUCTURE\n                                                 ^^^^^^^^" REJECTION-TEXT:HAS? TTRUE
s\"   = help: keep the view out of the family a pointer reaches, as in `STRUCTURE node<a>` with `FIELD next ^node<a>`, and `STRUCTURE walk<a,p,q>` with `FIELD at ^node<a>` and `FIELD w read-view<p,q,n>`\n" DECL-DIAG:HAS? TTRUE
DECL-DIAG:PROSE
s" STRUCTURE sdgafter<q> FIELD w read-view<q,q,n> FIELD next ^sdgafter<q> ;STRUCTURE" TEST-EVAL:RC 70 T=
DECL-DIAG:TEXT$ s" error[" STR:COUNT-SUB 1 T=
s\" error[E-BAD-DECLARATION]: bad structure declaration `sdgafter`\n" DECL-DIAG:HAS? TTRUE
s" sdgafter" s" a pointer cannot reach `sdgafter`, which takes a scope or region" DECL-DIAG:CAUSE? TTRUE
DECL-DIAG:TEXT$ s\" = evaluated: STRUCTURE sdgafter<q> FIELD w read-view<q,q,n> FIELD next ^sdgafter<q> ;STRUCTURE\n                                                                        ^^^^^^^^" REJECTION-TEXT:HAS? TTRUE
s\"   = help: keep the view out of the family a pointer reaches, as in `STRUCTURE node<a>` with `FIELD next ^node<a>`, and `STRUCTURE walk<a,p,q>` with `FIELD at ^node<a>` and `FIELD w read-view<p,q,n>`\n" DECL-DIAG:HAS? TTRUE
\ Beneath a pointer a family's arguments are judged as the pointee itself.
DECL-DIAG:PROSE
s" STRUCTURE sdgopt<p,q> FIELD x ^option<read-view<p,q,n>> ;STRUCTURE" TEST-EVAL:RC 70 T=
DECL-DIAG:TEXT$ s" error[" STR:COUNT-SUB 1 T=
s\" error[E-BAD-DECLARATION]: bad structure declaration `sdgopt`\n" DECL-DIAG:HAS? TTRUE
s" read-view" s" a pointer cannot reach `read-view`, which takes a scope or region" DECL-DIAG:CAUSE? TTRUE
s\"   = help: hold the view in the field itself, as in `STRUCTURE box<p,q>` with `FIELD x read-view<p,q,n>`\n" DECL-DIAG:HAS? TTRUE
\ Beneath a family only rendered source declares, the check judges its
\ arguments the same.
DECL-DIAG:PROSE
: SDG-LATE ( -- ) s\" s\" STRUCTURE sdglate<a> FIELD y ^a ;STRUCTURE\" evaluate\nSTRUCTURE sdgfwd<p,q> FIELD x ^sdglate<read-view<p,q,n>> ;STRUCTURE" VERIFY:SOURCE-BUF ;
' SDG-LATE catch 70 T=
s\" error[E-BAD-DECLARATION]: bad structure declaration `sdgfwd`\n" DECL-DIAG:HAS? TTRUE
\ CAUSE? reads the note only TEST-EVAL writes: the place and label stand for it.
s\"  --> <input>:2:40\n" DECL-DIAG:HAS? TTRUE
s\" ^ a pointer cannot reach `read-view`, which takes a scope or region\n" DECL-DIAG:HAS? TTRUE
s\"   = help: hold the view in the field itself, as in `STRUCTURE box<p,q>` with `FIELD x read-view<p,q,n>`\n" DECL-DIAG:HAS? TTRUE
\ A pointer reaches no user family with a scope parameter either: rejected at
\ its name.
DECL-DIAG:PROSE
s" STRUCTURE sdgscoped<p> FIELD v read-view<p,p,u8> ;STRUCTURE" TEST-EVAL:RC 0 T=
DECL-DIAG:PROSE
s" STRUCTURE sdgtoscoped<p> FIELD q ^sdgscoped<p> ;STRUCTURE" TEST-EVAL:RC 70 T=
DECL-DIAG:TEXT$ s" error[" STR:COUNT-SUB 1 T=
s\" error[E-BAD-DECLARATION]: bad structure declaration `sdgtoscoped`\n" DECL-DIAG:HAS? TTRUE
s" sdgscoped" s" a pointer cannot reach `sdgscoped`, which takes a scope or region" DECL-DIAG:CAUSE? TTRUE
s\"   = help: hold the view in the field itself, as in `STRUCTURE box<p,q>` with `FIELD x read-view<p,q,n>`\n" DECL-DIAG:HAS? TTRUE
\ A concrete type where a scope or region parameter goes rejects at that
\ argument, helped by its slot.
REJECTION:CAPTURE
: SDG-RV ( -- ) s" STRUCTURE sdgrv FIELD x read-view<n,n,n> ;STRUCTURE" VERIFY:SOURCE-BUF ;
' SDG-RV catch 70 T=
REJECTION:BUFFER$ S\" error[E-BAD-DECLARATION]: bad structure declaration `sdgrv`\n --> <input>:1:35\n  |\n1 | STRUCTURE sdgrv FIELD x read-view<n,n,n> ;STRUCTURE\n  |                                   ^ type argument must be a scope parameter\n  = help: pass a parameter the header lists, as in `STRUCTURE box<p,q>` with `FIELD v read-view<p,q,u8>`\n\n" STR:CONTAINS? TTRUE
REJECTION:CAPTURE
: SDG-MV ( -- ) s" STRUCTURE sdgmv<p,q> FIELD x mut-view<p,q,n> ;STRUCTURE" VERIFY:SOURCE-BUF ;
' SDG-MV catch 70 T=
REJECTION:BUFFER$ S\" error[E-BAD-DECLARATION]: bad structure declaration `sdgmv`\n --> <input>:1:43\n  |\n1 | STRUCTURE sdgmv<p,q> FIELD x mut-view<p,q,n> ;STRUCTURE\n  |                                           ^ type argument must be a region parameter\n  = help: pass a parameter the header lists, as in `STRUCTURE box<p,q,s>` with `FIELD v mut-view<p,q,s,u8>`\n\n" STR:CONTAINS? TTRUE
\ A type spaced across one line is marked for its whole written span.
: SDG-SPACED ( -- ) s" STRUCTURE sdgsp FIELD f option<n,    n> ;STRUCTURE" VERIFY:SOURCE-BUF ;
DECL-DIAG:PROSE
' SDG-SPACED catch 70 T=
s\"  ^^^^^^^^^^^^^^^ type has too many arguments\n" DECL-DIAG:HAS? TTRUE

\ A field may point at its own family: three linked records walk round, MAKE and
\ UNMAKE certify, and a pointer to a pointer or to a span of itself declares.
STRUCTURE sdsnode DERIVE addr FIELD id n FIELD next ^sdsnode ;STRUCTURE
3 TYPED-BUFFER SDS-NODES sdsnode
: SDS-LINK ( -- )
   11 0 SDS-NODES SDSNODE:ID !  22 1 SDS-NODES SDSNODE:ID !  33 2 SDS-NODES SDSNODE:ID !
   1 SDS-NODES 0 SDS-NODES SDSNODE:NEXT !
   2 SDS-NODES 1 SDS-NODES SDSNODE:NEXT !
   0 SDS-NODES 2 SDS-NODES SDSNODE:NEXT ! ;
: SDS-AT ( n -- n )                     \ the id k links on from the first record
   {: k:n :}
   0 SDS-NODES k 0 ?do SDSNODE:NEXT @ loop SDSNODE:ID @ ;
SDS-LINK
0 SDS-AT 11 T=  1 SDS-AT 22 T=  2 SDS-AT 33 T=  3 SDS-AT 11 T=
s" SDSMK ( n ^sdsnode -- sdsnode ) SDSNODE:MAKE" CHECK-QUIET-CANDIDATE! -1 T=
s" SDSUN ( sdsnode -- n ^sdsnode ) SDSNODE:UNMAKE" CHECK-QUIET-CANDIDATE! -1 T=
s" STRUCTURE sdsback FIELD id n FIELD back ^^sdsback ;STRUCTURE" TEST-EVAL:RC 0 T=
s" STRUCTURE sdspspan FIELD id n FIELD s ^SPAN:span<sdspspan> ;STRUCTURE" TEST-EVAL:RC 0 T=

\ A parametric family pointing at itself: pairing two of its applications ends,
\ a generic and a concrete accessor certify, and a mismatched one is rejected.
STRUCTURE sdsplist<a> DERIVE addr FIELD v a FIELD next ^sdsplist<a> ;STRUCTURE
s" SDSPG ( ^sdsplist<a> -- ^sdsplist<a> ) SDSPLIST:NEXT @" CHECK-QUIET-CANDIDATE! -1 T=
s" SDSPC ( ^sdsplist<n> -- ^sdsplist<n> ) SDSPLIST:NEXT @" CHECK-QUIET-CANDIDATE! -1 T=
s" SDSPX ( ^sdsplist<n> -- ^sdsplist<f> ) SDSPLIST:NEXT @" CHECK-QUIET-CANDIDATE! 0 T=
STRUCTURE sdsplistn<a> DERIVE addr FIELD v a FIELD next ^sdsplistn<n> ;STRUCTURE
s" SDSNG ( ^sdsplistn<a> -- ^sdsplistn<n> ) SDSPLISTN:NEXT @" CHECK-QUIET-CANDIDATE! -1 T=
s" SDSNC ( ^sdsplistn<n> -- ^sdsplistn<n> ) SDSPLISTN:NEXT @" CHECK-QUIET-CANDIDATE! -1 T=

\ An addr family's parameter takes a record through its words and generic ones.
package SDVEC
public
STRUCTURE sdvbox<t> OPAQUE DERIVE addr FIELD k n FIELD j n ;STRUCTURE
ENUM sdvshade
   VARIANT dark FIELD k n ;VARIANT
   VARIANT light FIELD k n ;VARIANT
;ENUM
TYPED-VARIABLE SDV-BOX sdvbox<sdvshade>
: SDV-K ( ^sdvbox<sdvshade> -- ^n ) SDVBOX-K ;
: SDV-CNT ( ^sdvbox<t> -- n ) SDVBOX-K @ ;
: SDV-SHADE-CNT ( ^sdvbox<sdvshade> -- n ) SDV-CNT ;
: SDV-PICK ( ^VEC:vector<sdvshade> n -- ^sdvshade ) VEC:AT ;
: SDV-STRIDE? ( ^VEC:vector<sdvshade> -- bool )
   {: v:^ :}
   v 1 SDV-PICK v 0 SDV-PICK -  [type] sdvshade width>n = ;
: SDV-RUN ( -- n bool )
   7 SDV-BOX SDV-K !  SDV-BOX SDV-SHADE-CNT
   HEAP:ALLOCATOR 2 [type] sdvshade VEC:NEW {: v:^ :}
   v SDV-STRIDE?  v VEC:DELETE ;
;package
SDVEC:SDV-RUN TTRUE 7 T=

\ The declaring package's own `*` does not reach its structure's AT: another
\ package reads element 2 of three through it.
package SDSTARP
: * ( n n -- n ) + ;
public
STRUCTURE trio DERIVE addr FIELD a n FIELD b n FIELD c n ;STRUCTURE
;package
package SDSTARQ
3 TYPED-BUFFER SDSTAR-BUF SDSTARP:trio
: SDSTAR-PUT ( n n -- )
   {: v:n i:n :}
   v v 1 + v 2 + SDSTARP-TRIO:MAKE i SDSTAR-BUF ! ;
public
: SDSTAR-THIRD ( -- n )
   100 0 SDSTAR-PUT  200 1 SDSTAR-PUT  300 2 SDSTAR-PUT
   0 SDSTAR-BUF 2 SDSTARP-TRIO:AT SDSTARP-TRIO:A @ ;
;package
SDSTARQ:SDSTAR-THIRD 300 T=

\ Its own family may be an argument its family holds only beneath `^`: a span's
\ element, a nullable's. One held by value is rejected.
s" STRUCTURE sdsvspan FIELD s SPAN:span<sdsvspan> ;STRUCTURE" TEST-EVAL:RC 0 T=
DECL-DIAG:PROSE
s" STRUCTURE sdsvopt FIELD next option<sdsvopt> ;STRUCTURE" TEST-EVAL:RC 70 T=
s\" error[E-BAD-DECLARATION]: bad structure declaration `sdsvopt`\n" DECL-DIAG:HAS? TTRUE
s" sdsvopt" s" type cannot recursively name its owner" DECL-DIAG:CAUSE? TTRUE
s\"   = help: name the structure being declared only beneath `^`, as in `FIELD next ^node`\n" DECL-DIAG:HAS? TTRUE
s" ENUM sdsvlist VARIANT sdsvnil ;VARIANT VARIANT sdsvcons FIELD tail nullable<sdsvlist> ;VARIANT ;ENUM HEAP SDSV-LISTS sdsvlist" TEST-EVAL:RC 0 T=
s" MUTUAL sdsvma sdsvmb STRUCTURE sdsvma FIELD b nullable<sdsvmb> ;STRUCTURE STRUCTURE sdsvmb FIELD a nullable<sdsvma> ;STRUCTURE ;MUTUAL HEAP SDSV-MAS sdsvma" TEST-EVAL:RC 0 T=

\ A record linked to its own family through nullable: two zero-filled records,
\ linked and walked.
STRUCTURE sdnnode DERIVE addr
   FIELD next nullable<sdnnode>
   FIELD v n
;STRUCTURE
HEAP SDN-NODES sdnnode
: SDN-SUM ( nullable<sdnnode> -- n )
   MATCH nullable
      none OF 0 ENDOF
      some OF {: p:^sdnnode :} p SDNNODE:NEXT @ RECURSE 10 * p SDNNODE:V @ + ENDOF
   ;MATCH ;
: SDN-LIST ( -- n )
   SDN-NODES-NEW {: a:^sdnnode :}  SDN-NODES-NEW {: b:^sdnnode :}
   1 a SDNNODE:V !  2 b SDNNODE:V !
   b NULLABLE:SOME a SDNNODE:NEXT !
   a NULLABLE:SOME SDN-SUM ;
SDN-LIST 21 T=

\ A generic family named through a slot its family holds only beneath `^`: the
\ width and storage walks never measure that slot, so they end.
STRUCTURE sdgnode<a> DERIVE addr
   FIELD next nullable<sdgnode<a>>
   FIELD v a
;STRUCTURE
HEAP SDG-NODES sdgnode<n>
: SDG-SUM ( nullable<sdgnode<n>> -- n )
   MATCH nullable
      none OF 0 ENDOF
      some OF {: p:^sdgnode<n> :} p SDGNODE:NEXT @ RECURSE 10 * p SDGNODE:V @ + ENDOF
   ;MATCH ;
: SDG-LIST ( -- n )
   SDG-NODES-NEW {: a:^sdgnode<n> :}  SDG-NODES-NEW {: b:^sdgnode<n> :}
   3 a SDGNODE:V !  4 b SDGNODE:V !
   b NULLABLE:SOME a SDGNODE:NEXT !
   a NULLABLE:SOME SDG-SUM ;
SDG-LIST 43 T=
s" STRUCTURE sdgspan<a> FIELD s SPAN:span<sdgspan<a>> FIELD v a ;STRUCTURE" TEST-EVAL:RC 0 T=
s" ENUM sdglist<a> VARIANT sdgnil ;VARIANT VARIANT sdgcons FIELD hd a FIELD tl nullable<sdglist<a>> ;VARIANT ;ENUM HEAP SDG-LISTS sdglist<n>" TEST-EVAL:RC 0 T=
s" MUTUAL sdgma<x> sdgmb<x> STRUCTURE sdgma<x> FIELD b nullable<sdgmb<x>> FIELD v x ;STRUCTURE STRUCTURE sdgmb<x> FIELD a nullable<sdgma<x>> FIELD w x ;STRUCTURE ;MUTUAL HEAP SDG-MAS sdgma<n>" TEST-EVAL:RC 0 T=

\ A family argument may be a pointer to the declared family; a span of pointers stored in
\ the field comes back.
STRUCTURE sdpnode DERIVE addr
   FIELD kind n
   FIELD kept SPAN:span<^sdpnode>
;STRUCTURE
2 TYPED-BUFFER SDP-NODES sdpnode
2 TYPED-BUFFER SDP-REFS ^sdpnode
: SDP-KEPT ( -- n n )
   7 1 SDP-NODES SDPNODE:KIND !
   1 SDP-NODES 1 SDP-REFS !
   0 SDP-REFS 2 cells SPAN:MAKE 0 SDP-NODES SDPNODE:KEPT !
   0 SDP-NODES SDPNODE:KEPT @ span> {: b:^ l:n :}
   b 1 cells + @ SDPNODE:KIND @ l ;
SDP-KEPT 2 cells T= 7 T=

\ A type left open at `;STRUCTURE` is unclosed and `^` with no pointee a pointer without
\ one; a type's tokens may stand on two lines and hold blanks, as a declaration's do.
DECL-DIAG:PROSE
s" STRUCTURE sdpopen FIELD kept SPAN:span<^ ;STRUCTURE" TEST-EVAL:RC 70 T=
s\" error[E-BAD-DECLARATION]: bad structure declaration `sdpopen`\n" DECL-DIAG:HAS? TTRUE
s" SPAN:span<^" s" unclosed type application" DECL-DIAG:CAUSE? TTRUE
s\"   = help: close each `<` of the type with `>` before the next clause\n" DECL-DIAG:HAS? TTRUE
s\" STRUCTURE sdpline FIELD kept SPAN:span<\n   ^sdpline> ;STRUCTURE" TEST-EVAL:RC 0 T=
s" STRUCTURE sdpspaced FIELD kept SPAN:span< ^sdpspaced > ;STRUCTURE" TEST-EVAL:RC 0 T=
\ A type that runs past its line is marked up to that line's end.
DECL-DIAG:PROSE
s\" STRUCTURE rqml FIELD f option<n,\n  n> ;STRUCTURE" TEST-EVAL:RC 70 T=
s" option<n," s" type has too many arguments" DECL-DIAG:CAUSE? TTRUE
DECL-DIAG:PROSE
s" STRUCTURE sdpbare FIELD kept SPAN:span<^> ;STRUCTURE" TEST-EVAL:RC 70 T=
s\" error[E-BAD-DECLARATION]: bad structure declaration `sdpbare`\n" DECL-DIAG:HAS? TTRUE
s" ^" s" pointer without a pointee" DECL-DIAG:CAUSE? TTRUE
s\"   = help: spell a pointer `^T`, `^` joined to the type it points at, as in `FIELD next ^node`\n" DECL-DIAG:HAS? TTRUE

\ A pointer to its own family is a pointer to a linear value when the family
\ holds one, in either field order: judged once the fields are committed.
package SDSELF
public
DEFLINEAR SDSELF:tok
;package
DECL-DIAG:PROSE
s" STRUCTURE sdslnode FIELD next ^sdslnode FIELD t SDSELF:tok ;STRUCTURE" TEST-EVAL:RC 70 T=
s\" error[E-BAD-DECLARATION]: bad structure declaration `sdslnode`\n" DECL-DIAG:HAS? TTRUE
s" sdslnode" s" type is a pointer to a linear value and cannot own it" DECL-DIAG:CAUSE? TTRUE
DECL-DIAG:PROSE
s" STRUCTURE sdslnode2 FIELD t SDSELF:tok FIELD next ^sdslnode2 ;STRUCTURE" TEST-EVAL:RC 70 T=
s\" error[E-BAD-DECLARATION]: bad structure declaration `sdslnode2`\n" DECL-DIAG:HAS? TTRUE
s" sdslnode2" s" type is a pointer to a linear value and cannot own it" DECL-DIAG:CAUSE? TTRUE
DECL-DIAG:PROSE
s" STRUCTURE sdslnul FIELD t SDSELF:tok FIELD next nullable<sdslnul> ;STRUCTURE" TEST-EVAL:RC 70 T=
s\" error[E-BAD-DECLARATION]: bad structure declaration `sdslnul`\n" DECL-DIAG:HAS? TTRUE
s" sdslnul" s" type is a pointer to a linear value and cannot own it" DECL-DIAG:CAUSE? TTRUE

\ hostile declarations: a field spelled like a fragment of the message is
\ reported as the token it is, and exactly one rejection is emitted.
DECL-DIAG:PROSE
s" STRUCTURE sdgforge FIELD duplicate n FIELD duplicate n ;STRUCTURE" TEST-EVAL:RC 70 T=
s\" error[E-BAD-DECLARATION]: bad structure declaration `sdgforge`\n" DECL-DIAG:HAS? TTRUE
s" duplicate" s" duplicate field name" DECL-DIAG:CAUSE? TTRUE
s\"   = help: give each field of the structure its own name\n" DECL-DIAG:HAS? TTRUE
DECL-DIAG:TEXT$ s" error[" STR:COUNT-SUB 1 T=
DECL-DIAG:TEXT$ REJECTION:PATH$ STR:CONTAINS? TTRUE   \ the record names the loading file

\ a family name spelled like one of the JSON packet's own keys keeps key and
\ value distinguishable, and a token carrying a double quote is escaped rather
\ than closing the JSON string early.
DECL-DIAG:JSON
s" STRUCTURE token FIELD z n FIELD z n ;STRUCTURE" TEST-EVAL:RC 70 T=
s\" \"message\":\"bad structure declaration `token`\"" DECL-DIAG:HAS? TTRUE
s\" \"token\":\"z\"" DECL-DIAG:HAS? TTRUE
s\" \"label\":\"duplicate field name\"" DECL-DIAG:HAS? TTRUE
s\" \"help\":\"give each field of the structure its own name\"" DECL-DIAG:HAS? TTRUE

DECL-DIAG:JSON
s\" STRUCTURE sdgquote FIELD aq\"b n ;STRUCTURE" TEST-EVAL:RC 70 T=
s\" \"token\":\"aq\\\"b\"" DECL-DIAG:HAS? TTRUE
s\" \"message\":\"bad structure declaration `sdgquote`\"" DECL-DIAG:HAS? TTRUE

\ accepted declarations stay silent.
DECL-DIAG:PROSE
s" STRUCTURE sdgok1 FIELD a n ;STRUCTURE" TEST-EVAL:RC 0 T=
s" STRUCTURE sdgok2 ;STRUCTURE" TEST-EVAL:RC 0 T=
s" STRUCTURE sdgok3<a> FIELD a a ;STRUCTURE" TEST-EVAL:RC 0 T=
s" STRUCTURE sdgok4 DERIVE eq FIELD a n ;STRUCTURE" TEST-EVAL:RC 0 T=
DECL-DIAG:SILENT? TTRUE

\ the armed duplicate-family reason, which no case above reaches: it is armed at
\ SD-REGISTER, immediately before the registry call that can raise it.
DECL-DIAG:PROSE
s" STRUCTURE sdgtwice FIELD a n ;STRUCTURE" TEST-EVAL:RC 0 T=
DECL-DIAG:PROSE
s" STRUCTURE sdgtwice FIELD b n ;STRUCTURE" TEST-EVAL:RC 70 T=
s\" error[E-BAD-DECLARATION]: bad structure declaration `sdgtwice`\n" DECL-DIAG:HAS? TTRUE
s" sdgtwice" s" duplicate family" DECL-DIAG:CAUSE? TTRUE
s\"   = help: rename the family: this package already declares a family with this name\n" DECL-DIAG:HAS? TTRUE

\ SD-CLOSE arms no reason of its own: the generator's rejects are raised past the
\ last token this front end holds, so they are answered from the packet's code
\ table. The over-long span cap and its "..." marker belong to the shared packet
\ and are pinned once, in test/enum-decl-suite.f section 22h.
DECL-DIAG:PROSE
s" STRUCTURE sdgvrsv FIELD z sdgvrsv ;STRUCTURE" TEST-EVAL:RC 70 T=
s\" error[E-BAD-DECLARATION]: bad structure declaration `sdgvrsv`\n" DECL-DIAG:HAS? TTRUE
s" sdgvrsv" s" type cannot recursively name its owner" DECL-DIAG:CAUSE? TTRUE
s\"   = help: name the structure being declared only beneath `^`, as in `FIELD next ^node`\n" DECL-DIAG:HAS? TTRUE

DECL-DIAG:OFF

\ tools/check.f's declaration pre-pass replays each STRUCTURE it reads, so the
\ source after it is checked against the family's generated words, a buffer
\ counted by a constant whose value the source states included. A declaration
\ left to the run defers each use of its type and words, from any package, and
\ no other unknown word. One --all-errors --verify-only run reports each
\ rejection asserted here, and no other. The dangling FIELD ends the fixture:
\ its body runs to the end of input.
package struct-check-test
private

create SC-PATH PATH-CAP allot   variable SC-PATH-U
TYPED-VARIABLE SC-ERR ^VEC:vector<u8>
TYPED-VARIABLE SC-WANT ^VEC:vector<u8>  \ a record's head and path lines, as long as TMPDIR makes them

: SC-NEW ( -- ^VEC:vector<u8> ) HEAP:ALLOCATOR 0 [type] u8 VEC:NEW ;
: SC-FILE ( -- str ) SC-PATH SC-PATH-U @ >str ;
: SC-ERR$ ( -- str ) SC-ERR @ VEC:BYTES ;
: SB-LINE ( str -- ) SB-APPEND 10 SB-APPEND-C ;

: SC-SRC$ ( -- str )
   SB-RESET
   s" STRUCTURE rpsdh POLICY packed-tag DERIVE eq FIELD one n ;STRUCTURE" SB-LINE
   s" STRUCTURE rpsdbuf FIELD a n BUFFER b 13 FIELD c n ;STRUCTURE" SB-LINE
   s" : SB1 ( n n n n -- rpsdbuf ) RPSDBUF:MAKE ;" SB-LINE
   s" : SB1BAD ( n n n n n -- rpsdbuf ) RPSDBUF:MAKE ;" SB-LINE
   s" package pa public" SB-LINE
   s" 16 constant IDB  IDB constant IDC" SB-LINE
   s" STRUCTURE held FIELD a n BUFFER id IDB ;STRUCTURE" SB-LINE
   s" STRUCTURE heldc FIELD a n BUFFER id IDC ;STRUCTURE" SB-LINE
   s" ;package" SB-LINE
   s" : SCH ( -- pa:held ) 1 2 3 PA-HELD:MAKE ;" SB-LINE
   s" : SCHBAD ( -- pa:held ) 1 2 PA-HELD:MAKE ;" SB-LINE
   s" : SCCBAD ( -- pa:heldc ) 1 2 PA-HELDC:MAKE ;" SB-LINE
   s" STRUCTURE rpsdbad FIELD one nope ;STRUCTURE" SB-LINE
   s\" 16 s\" x\" constant K drop drop" SB-LINE
   s" STRUCTURE rpsdk BUFFER id K ;STRUCTURE" SB-LINE
   s" package pc public" SB-LINE
   s" : HB ( -- n ) 16 ;" SB-LINE
   s" HB constant IDH" SB-LINE
   s" STRUCTURE hd FIELD a n BUFFER id IDH ;STRUCTURE" SB-LINE
   s" ;package" SB-LINE
   s" package pd public" SB-LINE
   s" : SCPH ( -- n ) 1 2 3 PC-HD:MAKE PC-HD:UNMAKE + + ;" SB-LINE
   s" STRUCTURE rpsdg FIELD h ^pc:hd ;STRUCTURE" SB-LINE
   s" : SCPG ( -- ) 0 PD-RPSDG:MAKE drop ;" SB-LINE
   s" NEWTYPE rpsdw ^pc:hd" SB-LINE
   s" : SCPW ( rpsdw -- rpsdw ) ;" SB-LINE
   s" ;package" SB-LINE
   s" : SCPX ( -- ) SCPNOPE ;" SB-LINE
   s" : SCPQ ( -- ) NOPKG:SCQ ;  : SCPT ( NOPKG:sct -- ) drop ;" SB-LINE
   s" package scpe public" SB-LINE
   s" : HE ( -- n ) 16 ;  HE constant IDE" SB-LINE
   s" MUTUAL pebuf peop" SB-LINE
   s" STRUCTURE pebuf FIELD a n BUFFER b IDE ;STRUCTURE" SB-LINE
   s" STRUCTURE peop OPAQUE FIELD x n ;STRUCTURE ;MUTUAL" SB-LINE
   s" : SCPO ( n -- ) PEOP-MAKE drop ;" SB-LINE
   s" ;package" SB-LINE
   s" package pz private" SB-LINE
   s" NEWTYPE wrapz ^pc:hd" SB-LINE
   s" : SCZ5 ( -- ) NOPE ;" SB-LINE
   s" public" SB-LINE
   s" : SCZ6 ( -- ) NOPE6 ;" SB-LINE
   s" : SCZW ( wrapz -- wrapz ) ;" SB-LINE
   s" ;package" SB-LINE
   s" : SCKU ( ^rpsdk -- ^rpsdk ) ;" SB-LINE
   s" : SCNT ( nopetype -- ) drop ;" SB-LINE
   s" ENUM rpsdcolor red blue ;ENUM" SB-LINE
   s" STRUCTURE rpsden BUFFER id RPSDCOLOR:BLUE ;STRUCTURE" SB-LINE
   s" package pf private 16 constant IDP ;package" SB-LINE
   s" STRUCTURE rpsdpv BUFFER id PF:IDP ;STRUCTURE" SB-LINE
   s" : SCMK ( -- pc:hd ) 1 2 3 PC-HD:MAKE ;" SB-LINE
   s" : SCHOLDS ( pc:hd -- ) PC-HD:UNMAKE drop drop drop create ;" SB-LINE
   s" : SCMKH ( -- ) create does> ( -- pc:hd ) drop 1 2 3 PC-HD:MAKE ;" SB-LINE
   s" SCMKH scmkhh" SB-LINE
   s" : SCU7 ( -- ) scmkhh drop ;" SB-LINE
   s" : SCU4 ( -- ) SCNOPE4 ;" SB-LINE
   s" package pu public" SB-LINE
   s" : SCU5 ( -- ) SCNOPE5 ;" SB-LINE
   s" : SCU6 ( -- ) SCMK drop ;" SB-LINE
   s" ;package" SB-LINE
   s" : PU:SCQ ( -- pc:hd ) 1 2 3 PC-HD:MAKE ;" SB-LINE
   s" : SCU9 ( -- ) PU:SCQ drop ;" SB-LINE
   s" 1 TYPED-BUFFER scxb pc:hd" SB-LINE
   s" : SCU10 ( -- ) SCNOPE10 ;" SB-LINE
   s" package py : SCU11 ( -- ) SCNOPE11 ; ;package" SB-LINE
   s" : SCU12 ( -- ) 0 scxb drop ;" SB-LINE
   s" HEAP schp pc:hd" SB-LINE
   s" : SCU13 ( -- ) schp-NEW drop ;" SB-LINE
   s" : SCU14 ( -- ) schp drop ;" SB-LINE
   s" 1 2 3 PC-HD:MAKE SCHOLDS schx" SB-LINE
   s" : SCU8 ( -- ^u8 ) schx ;" SB-LINE
   s" STRUCTURE rpsdcm DERIVE addr   \ the header's comment" SB-LINE
   s"    FIELD a n   \ the first field" SB-LINE
   s"    \ FIELD x n" SB-LINE
   s"    ( FIELD y n ) FIELD b n" SB-LINE
   s" ;STRUCTURE" SB-LINE
   s" : SCCM ( n n -- rpsdcm ) RPSDCM:MAKE ;" SB-LINE
   s" : SCCMBAD ( n -- rpsdcm ) RPSDCM:MAKE ;" SB-LINE
   s" STRUCTURE rpsddangle FIELD" SB-LINE
   SB$ ;

: SC-ARGS ( CMD:command -- CMD:command )
   s" --load" CMD:ARG+  s" tools/check.f" CMD:ARG+
   s" --" CMD:ARG+  s" --all-errors" CMD:ARG+
   s" --verify-only" CMD:ARG+  SC-FILE CMD:ARG+ ;

: SC-KEEP ( CMD:command -- CMD:command )
   CMD:ERR$ {: err:str :}
   SC-ERR @ 0 VEC:RESIZE  err SC-ERR @ VEC:APPEND ;

\ The child's stdin is CMD's empty one.
: SC-CHECK ( CMD:command -- CMD:command )
   SC-ARGS  ENGINE-CANDIDATE:PATH$ TIME:FOREVER
   CMD:RUN-OUTCOME {: oc :}
   CMD:OUT$ {: out:str :}
   CMD:ERR$ {: err:str :}
   SC-SRC$ out err oc 70 T-ENDING-EXITED=  SC-KEEP ;

: SC-RUN ( -- )
   SC-FILE SC-SRC$ FS:WRITE-ALL
   [: SC-CHECK ;] CMD:WITH-COMMAND ;

: SC-WANT+ ( str -- ) SC-WANT @ VEC:APPEND ;
: SC-WANT-C ( u8 -- ) SC-WANT @ VEC:PUSH c! ;
\ The gutter before `-->` is as wide as PLACE's line number.
: SC-GUTTER ( str -- ) {: p:str :}
   1 BEGIN p STR:DATA over + c@ $3A <> WHILE 32 SC-WANT-C 1 + REPEAT drop ;

\ The record headed HEAD is placed at the fixture's PLACE, `:line:column`, and
\ its caret says LABEL.
: SC-RECORD ( str str str -- ) {: h:str p:str l:str :}
   SC-WANT @ 0 VEC:RESIZE  h SC-WANT+  10 SC-WANT-C
   p SC-GUTTER  s" --> " SC-WANT+  SC-FILE SC-WANT+
   p SC-WANT+  10 SC-WANT-C
   SC-ERR$ SC-WANT @ VEC:BYTES STR:CONTAINS? TTRUE
   SB-RESET  s" ^ " SB-APPEND  l SB-LINE
   SC-ERR$ SB$ STR:CONTAINS? TTRUE ;

: SC-PATH! ( -- )
   s" habu-structure-decl" FS:MKTEMP-DIR {: dir:str :}
   dir FS:CLEANUP-TREE+
   dir s" structure-decl-check.f" SC-PATH FS:JOIN-PATH SC-PATH-U ! ;
SC-PATH!
SC-NEW SC-ERR !  SC-NEW SC-WANT !
SC-RUN
SC-ERR$ s" error[" STR:COUNT-SUB 19 T=
s" error[E-MISMATCH]: SB1BAD ends with n rpsdbuf on the stack; its signature promises rpsdbuf"
   s" :4:35" s" the stack holds n rpsdbuf after this" SC-RECORD
s" error[E-INPUT-UNDERFLOW]: input underflow: the call takes more cells than the definition's declared inputs leave (needs 3, has 2)"
   s" :11:29" s" reaches below the inputs" SC-RECORD
s" error[E-INPUT-UNDERFLOW]: input underflow: the call takes more cells than the definition's declared inputs leave (needs 3, has 2)"
   s" :12:30" s" reaches below the inputs" SC-RECORD
s" error[E-BAD-DECLARATION]: bad structure declaration `rpsdbad`"
   s" :13:29" s" unknown type" SC-RECORD
\ A string literal leaves K's value unstated, a colon word IDH's and IDE's: the
\ uses of hd, rpsdg, rpsdw and peop's private PEOP-MAKE are deferred.
SC-ERR$ s" warning[W-CHECK-DEFERRED]" STR:COUNT-SUB 25 T=
s" warning[W-CHECK-DEFERRED]: the check leaves buffer byte count `K` to the run because only the run defines its value"
   s" :15:27" s" value known only to the run" SC-RECORD
s" warning[W-CHECK-DEFERRED]: the check leaves buffer byte count `IDH` to the run because only the run defines its value"
   s" :19:34" s" value known only to the run" SC-RECORD
s" warning[W-CHECK-DEFERRED]: the check leaves buffer byte count `IDE` to the run because only the run defines its value"
   s" :33:36" s" value known only to the run" SC-RECORD
s" warning[W-CHECK-DEFERRED]: the check cannot follow the source from `PEOP-MAKE` on and leaves it to the run"
   s" :35:17" s" not checked from here" SC-RECORD
s" error[E-UNDEFINED]: cannot find word `SCPNOPE`"
   s" :28:15" s" not found" SC-RECORD
s" error[E-UNDEFINED]: cannot find word `NOPKG:SCQ`"
   s" :29:15" s" not found" SC-RECORD
s" error[E-UNKNOWN-SIGNATURE-TYPE]: unknown type `NOPKG:sct` in signature"
   s" :29:37" s" unknown type" SC-RECORD
\ wrapz and rpsdk mark only their own types: their uses are deferred, while
\ NOPE, NOPE6 and nopetype stay rejected.
s" warning[W-CHECK-DEFERRED]: the check cannot follow the source from `wrapz` on and leaves it to the run"
   s" :42:10" s" not checked from here" SC-RECORD
s" warning[W-CHECK-DEFERRED]: the check cannot follow the source from `rpsdk` on and leaves it to the run"
   s" :44:11" s" not checked from here" SC-RECORD
s" error[E-UNDEFINED]: cannot find word `NOPE`"
   s" :39:15" s" not found" SC-RECORD
s" error[E-UNDEFINED]: cannot find word `NOPE6`"
   s" :41:15" s" not found" SC-RECORD
s" error[E-UNKNOWN-SIGNATURE-TYPE]: unknown type `nopetype` in signature"
   s" :45:10" s" unknown type" SC-RECORD
\ An enum variant and another package's private constant are rejected as a
\ count, as the load rejects them.
s" error[E-BAD-DECLARATION]: bad structure declaration `rpsden`"
   s" :47:28" s" buffer byte count must be a number or a constant above 0" SC-RECORD
s" error[E-BAD-DECLARATION]: bad structure declaration `rpsdpv`"
   s" :49:28" s" buffer byte count must be a number or a constant above 0" SC-RECORD
\ A word made over hd marks only its own name, so SCNOPE4 and SCNOPE5 stay
\ undefined; the statement calling PC-HD:MAKE marks its wordlist, so schx defers.
s" warning[W-CHECK-DEFERRED]: the check cannot follow the source from `scmkhh` on and leaves it to the run"
   s" :54:15" s" not checked from here" SC-RECORD
s" error[E-UNDEFINED]: cannot find word `SCNOPE4`"
   s" :55:15" s" not found" SC-RECORD
s" error[E-UNDEFINED]: cannot find word `SCNOPE5`"
   s" :57:15" s" not found" SC-RECORD
s" warning[W-CHECK-DEFERRED]: the check cannot follow the source from `SCMK` on and leaves it to the run"
   s" :58:15" s" not checked from here" SC-RECORD
\ A storage word over hd marks only the words it makes, so SCNOPE10, SCNOPE11
\ and HEAP's unmade schp stay undefined while the uses of scxb and schp-NEW defer.
s" error[E-UNDEFINED]: cannot find word `SCNOPE10`"
   s" :63:16" s" not found" SC-RECORD
s" error[E-UNDEFINED]: cannot find word `SCNOPE11`"
   s" :64:27" s" not found" SC-RECORD
s" error[E-UNDEFINED]: cannot find word `schp`"
   s" :68:16" s" not found" SC-RECORD
s" warning[W-CHECK-DEFERRED]: the check cannot follow the source from `scxb` on and leaves it to the run"
   s" :65:18" s" not checked from here" SC-RECORD
s" warning[W-CHECK-DEFERRED]: the check cannot follow the source from `schp-NEW` on and leaves it to the run"
   s" :67:16" s" not checked from here" SC-RECORD
s" warning[W-CHECK-DEFERRED]: the check cannot follow the source from `schx` on and leaves it to the run"
   s" :70:19" s" not checked from here" SC-RECORD
\ rpsdcm's comments declare nothing: MAKE takes its two fields.
s" error[E-INPUT-UNDERFLOW]: input underflow: the call takes more cells than the definition's declared inputs leave (needs 2, has 1)"
   s" :77:27" s" reaches below the inputs" SC-RECORD
s" error[E-BAD-DECLARATION]: bad structure declaration `rpsddangle`"
   s" :79:1" s" missing field name" SC-RECORD
FS:CLEANUP-RUN
;package

\ A field may spell a keyword and a family name may contain one, but a public
\ family's field under DERIVE addr names its accessor and takes the definer rule.
DECL-DIAG:PROSE
s" STRUCTURE iffy FIELD if n FIELD variable n FIELD i n ;STRUCTURE" TEST-EVAL:RC 0 T=
DECL-DIAG:SILENT? TTRUE
DECL-DIAG:OFF
DECL-DIAG:PROSE
s" STRUCTURE sdkwa DERIVE addr FIELD x n FIELD if n ;STRUCTURE" TEST-EVAL:RC 70 T=
s\" error[E-RESERVED-DEFINITION]: `if` is a keyword and cannot name a definition\n" DECL-DIAG:HAS? TTRUE
s" if" s" reserved keyword" DECL-DIAG:CAUSE? TTRUE
DECL-DIAG:OFF

\ A field may name a linear family at any depth, and the structure then owns it
\ (TFAM-CONCRETE-LINEAR?); test/type-linear-suite.f checks how such values are used.
package SDLIN
public
DEFLINEAR SDLIN:tok                                   \ the linear owner these fixtures nest
;package

\ depth 1: a field naming the linear con itself.
s" STRUCTURE sdlbox FIELD t SDLIN:tok FIELD k n ;STRUCTURE" TEST-EVAL:RC 0 T=

\ depth 2: a field naming that linear family.
s" STRUCTURE sdlouter FIELD inner sdlbox FIELD z n ;STRUCTURE" TEST-EVAL:RC 0 T=

\ depth 3: the walk recurses again rather than stopping one level down.
s" STRUCTURE sdldeep FIELD d sdlouter ;STRUCTURE" TEST-EVAL:RC 0 T=

\ a sum reached through a product counts the same way.
s" ENUM sdlsum VARIANT hold FIELD m sdlbox ;VARIANT VARIANT none FIELD c n ;VARIANT ;ENUM" TEST-EVAL:RC 0 T=
s" STRUCTURE sdlviasum FIELD e sdlsum ;STRUCTURE" TEST-EVAL:RC 0 T=

\ a nested chain with no linear value anywhere declares too.
s" STRUCTURE sdlplain FIELD v n ;STRUCTURE" TEST-EVAL:RC 0 T=
s" STRUCTURE sdlplainer FIELD inner sdlplain ;STRUCTURE" TEST-EVAL:RC 0 T=

\ wrong role: the same word in the FIELD NAME position is a name, never a type.
s" STRUCTURE sdlrole FIELD sdlbox n ;STRUCTURE" TEST-EVAL:RC 0 T=

\ reordering: naming a family before it is declared is still an unknown type,
\ so acceptance comes from resolution and not from the spelling alone.
DECL-DIAG:PROSE
s" STRUCTURE sdlfwd FIELD m sdllater ;STRUCTURE" TEST-EVAL:RC 70 T=
s\" error[E-BAD-DECLARATION]: bad structure declaration `sdlfwd`\n" DECL-DIAG:HAS? TTRUE
s" sdllater" s" unknown type" DECL-DIAG:CAUSE? TTRUE
s\"   = help: name a type declared before this declaration: `n`, `^u8`, a header parameter, a" DECL-DIAG:HAS? TTRUE
DECL-DIAG:OFF

\ A name that resolves says why it cannot be a field type: a parametric family
\ named bare. A name that resolves to nothing reports unknown.
s" STRUCTURE sdlgen<a> FIELD a a ;STRUCTURE" TEST-EVAL:RC 0 T=
DECL-DIAG:PROSE
s" STRUCTURE sdlgenuse FIELD m sdlgen ;STRUCTURE" TEST-EVAL:RC 70 T=
s\" error[E-BAD-DECLARATION]: bad structure declaration `sdlgenuse`\n" DECL-DIAG:HAS? TTRUE
s" sdlgen" s" type is parametric and needs type arguments" DECL-DIAG:CAUSE? TTRUE
s\"   = help: give the family its type arguments, as in `box<n>`\n" DECL-DIAG:HAS? TTRUE
DECL-DIAG:OFF

\ A field may not name a pointer to a linear value. A pointer is a non-owning
\ boundary, so the linearity walk stops at the pointer node and the structure
\ would read non-linear, copying and dropping freely with a linear resource
\ behind the address. TFCL-NODE?, the node walk the linearity accounting
\ trusts, rejects the con and family spellings alike at every depth:
\ `^^sdlbox` rejects on the inner recursion, anchoring the diagnostic on
\ the family that owns the resource. A pointer to something that owns nothing
\ (`^n`, `^sdlplain`) stays legal.

\ the two spellings side by side. Naming the value owns it; pointing at it cannot.
s" STRUCTURE sdlowns FIELD m sdlbox ;STRUCTURE" TEST-EVAL:RC 0 T=

DECL-DIAG:PROSE
s" STRUCTURE sdlptr FIELD p ^sdlbox ;STRUCTURE" TEST-EVAL:RC 70 T=
s\" error[E-BAD-DECLARATION]: bad structure declaration `sdlptr`\n" DECL-DIAG:HAS? TTRUE
s" sdlbox" s" type is a pointer to a linear value and cannot own it" DECL-DIAG:CAUSE? TTRUE

\ the con spelling launders the same way, so the same rule rejects it, and the
\ diagnostic names the con it found rather than some enclosing family.
DECL-DIAG:PROSE
s" STRUCTURE sdlptrcon FIELD p ^SDLIN:tok ;STRUCTURE" TEST-EVAL:RC 70 T=
s\" error[E-BAD-DECLARATION]: bad structure declaration `sdlptrcon`\n" DECL-DIAG:HAS? TTRUE
s" SDLIN:tok" s" type is a pointer to a linear value and cannot own it" DECL-DIAG:CAUSE? TTRUE
\ an argument its family holds only beneath `^` is a pointee too.
DECL-DIAG:PROSE
s" STRUCTURE sdlnulcon FIELD p nullable<SDLIN:tok> ;STRUCTURE" TEST-EVAL:RC 70 T=
s\" error[E-BAD-DECLARATION]: bad structure declaration `sdlnulcon`\n" DECL-DIAG:HAS? TTRUE
s" SDLIN:tok" s" type is a pointer to a linear value and cannot own it" DECL-DIAG:CAUSE? TTRUE

\ depth: a second pointer does not launder past the rule. The inner recursion
\ rejects first, so the token names the family that owns the resource.
DECL-DIAG:PROSE
s" STRUCTURE sdlptr2 FIELD p ^^sdlbox ;STRUCTURE" TEST-EVAL:RC 70 T=
s\" error[E-BAD-DECLARATION]: bad structure declaration `sdlptr2`\n" DECL-DIAG:HAS? TTRUE
s" sdlbox" s" type is a pointer to a linear value and cannot own it" DECL-DIAG:CAUSE? TTRUE

\ reaching the resource through a nested family or through a sum is still reaching
\ it, so a pointer to either is rejected for the same reason.
DECL-DIAG:PROSE
s" STRUCTURE sdlptrdeep FIELD p ^sdldeep ;STRUCTURE" TEST-EVAL:RC 70 T=
s\" error[E-BAD-DECLARATION]: bad structure declaration `sdlptrdeep`\n" DECL-DIAG:HAS? TTRUE
s" sdldeep" s" type is a pointer to a linear value and cannot own it" DECL-DIAG:CAUSE? TTRUE
DECL-DIAG:PROSE
s" STRUCTURE sdlptrsum FIELD p ^sdlsum ;STRUCTURE" TEST-EVAL:RC 70 T=
s\" error[E-BAD-DECLARATION]: bad structure declaration `sdlptrsum`\n" DECL-DIAG:HAS? TTRUE
s" sdlsum" s" type is a pointer to a linear value and cannot own it" DECL-DIAG:CAUSE? TTRUE

\ a field anywhere in the body is checked, not just the first one, and the token
\ names the offending field's type rather than the declaration's first field.
DECL-DIAG:PROSE
s" STRUCTURE sdlptrlate FIELD a n FIELD p ^sdlbox FIELD c n ;STRUCTURE" TEST-EVAL:RC 70 T=
s\" error[E-BAD-DECLARATION]: bad structure declaration `sdlptrlate`\n" DECL-DIAG:HAS? TTRUE
s" sdlbox" s" type is a pointer to a linear value and cannot own it" DECL-DIAG:CAUSE? TTRUE

\ `^` lets a field name its own family only inside the pointee: by value after
\ it, or in the declaration after a rejected pointee, the name is rejected.
DECL-DIAG:PROSE
s" STRUCTURE sdlpquot FIELD q [ ^sdlpquot sdlpquot -- ] ;STRUCTURE" TEST-EVAL:RC 70 T=
s\" error[E-BAD-DECLARATION]: bad structure declaration `sdlpquot`\n" DECL-DIAG:HAS? TTRUE
s" sdlpquot" s" type cannot recursively name its owner" DECL-DIAG:CAUSE? TTRUE
s\"   = help: name the structure being declared only beneath `^`, as in `FIELD next ^node`\n" DECL-DIAG:HAS? TTRUE
DECL-DIAG:PROSE
s" STRUCTURE sdlpleak FIELD next ^Q ;STRUCTURE" TEST-EVAL:RC 70 T=
s\" error[E-BAD-DECLARATION]: bad structure declaration `sdlpleak`\n" DECL-DIAG:HAS? TTRUE
s" Q" s" unknown type" DECL-DIAG:CAUSE? TTRUE
s\"   = help: list the parameter in the header, as in `STRUCTURE box<a>`, before a field names it\n" DECL-DIAG:HAS? TTRUE
DECL-DIAG:PROSE
s" STRUCTURE sdlpafter FIELD me sdlpafter ;STRUCTURE" TEST-EVAL:RC 70 T=
s\" error[E-BAD-DECLARATION]: bad structure declaration `sdlpafter`\n" DECL-DIAG:HAS? TTRUE
s" sdlpafter" s" type cannot recursively name its owner" DECL-DIAG:CAUSE? TTRUE
s\"   = help: name the structure being declared only beneath `^`, as in `FIELD next ^node`\n" DECL-DIAG:HAS? TTRUE

\ the controls. A pointer to a family that owns nothing declares, so the rejects
\ above answer the POINTEE's linearity and not the word `^`.
s" STRUCTURE sdlptrok FIELD p ^sdlplain FIELD k n ;STRUCTURE" TEST-EVAL:RC 0 T=
s" STRUCTURE sdlptrok2 FIELD p ^^sdlplain ;STRUCTURE" TEST-EVAL:RC 0 T=
s" STRUCTURE sdlptrn FIELD p ^n ;STRUCTURE" TEST-EVAL:RC 0 T=

\ wrong role: the same words in the FIELD NAME position are names, never types.
\ Neither resolves and neither is rejected.
s" STRUCTURE sdlptrrole FIELD ptr n ;STRUCTURE" TEST-EVAL:RC 0 T=
s" STRUCTURE sdlptrrole2 FIELD sdlbox n ;STRUCTURE" TEST-EVAL:RC 0 T=

\ hostile comments. A body takes comments as code does, so a field inside one
\ is never read: neither pointer to a linear value is rejected.
s" STRUCTURE sdlptrpar FIELD v n ( FIELD p ^sdlbox ) ;STRUCTURE" TEST-EVAL:RC 0 T=
s\" STRUCTURE sdlptrbsl FIELD v n \\ FIELD p ^sdlbox\n;STRUCTURE" TEST-EVAL:RC 0 T=
\ A comment after the offending field cannot suppress the reject: the field is
\ resolved before anything following it is read.
DECL-DIAG:PROSE
s" STRUCTURE sdlptrtail FIELD p ^sdlbox ( note ) ;STRUCTURE" TEST-EVAL:RC 70 T=
s\" error[E-BAD-DECLARATION]: bad structure declaration `sdlptrtail`\n" DECL-DIAG:HAS? TTRUE
s" sdlbox" s" type is a pointer to a linear value and cannot own it" DECL-DIAG:CAUSE? TTRUE
DECL-DIAG:OFF
\ An unclosed `(` is rejected as in code, at the comment.
DECL-DIAG:PROSE
s" STRUCTURE sdlopen FIELD v n ( FIELD p n ;STRUCTURE" TEST-EVAL:RC 70 T=
s\" error[E-UNTERMINATED-COMMENT]: the comment `(` opens is never closed\n" DECL-DIAG:HAS? TTRUE
s\"   = help: close the comment with `)`\n" DECL-DIAG:HAS? TTRUE
DECL-DIAG:OFF

\ A trailing `\`, a whole-line `\` and a `( … )` between clauses declare
\ nothing: the record holds a and b alone.
STRUCTURE sdcmt DERIVE addr   \ the header's comment
   FIELD a n   \ the first field
   \ FIELD x n
   ( FIELD y n ) FIELD b n
;STRUCTURE
SDCMT:CELLS 2 T=
: SDCMT-RT ( n n -- n n ) SDCMT:MAKE SDCMT:UNMAKE ;
1 2 SDCMT-RT 2 T= 1 T=
\ A comment inside a field type is skipped too: h's type is `[ n -- n ]`.
STRUCTURE qcm DERIVE addr FIELD h [ n ( c ) -- n ] ;STRUCTURE
: QCM-MK ( [ n -- n ] -- qcm ) QCM:MAKE ;
: QCM-H ( ^qcm -- ^[ n -- n ] ) QCM:H ;

\ 15. DERIVE addr: one accessor per field plus AT / BYTES / CELLS, in the
\     family's spelling and wordlist, generated at commit because an accessor
\     takes a committed field id (src/core/structure-decl.f). The checker
\     derives each accessor's family, offset, extent, role and schema from the
\     field id, so the declared output type is judged.
DECL-DIAG:PROSE                                       \ this section rejects too: keep the output clean
STRUCTURE sdaddr
   DERIVE addr
   FIELD a n
   FIELD p ^u8
   FIELD c n
;STRUCTURE
2 TYPED-BUFFER SDA-BUF sdaddr

SDADDR:BYTES 24 T=                                    \ the size words BEGIN-STRUCTURE published
SDADDR:CELLS 3 T=

: SDA-W ( n ^u8 n n -- ) {: av:n pv:^ cv:n i:n :} av pv cv SDADDR:MAKE i SDA-BUF ! ;
: SDA-A ( n -- n ) SDA-BUF SDADDR:A @ ;
: SDA-C ( n -- n ) SDA-BUF SDADDR:C @ ;
: SDA-P ( n -- ^u8 ) SDA-BUF SDADDR:P @ ;
: SDA-UA ( n -- n ) SDA-BUF @ SDADDR:UNMAKE {: av:n pv:^ cv:n :} av ;
: SDA-UC ( n -- n ) SDA-BUF @ SDADDR:UNMAKE {: av:n pv:^ cv:n :} cv ;
: SDA-UP ( n -- ^u8 ) SDA-BUF @ SDADDR:UNMAKE {: av:n pv:^ cv:n :} pv ;

10 NULL-PTR 30 0 SDA-W
40 NULL-PTR 60 1 SDA-W
\ a field read through an accessor equals the same field read through UNMAKE,
\ for a scalar field, a pointer field, and the last field of the record
0 SDA-A 0 SDA-UA T=
0 SDA-C 0 SDA-UC T=
0 SDA-P 0 SDA-UP = TTRUE
1 SDA-A 40 T=
1 SDA-C 60 T=

\ AT strides by the committed width and PRESERVES the family, so the accessor of
\ the same family reads the next record; the stride is signed both ways.
: SDA-NEXT ( -- n ) 0 SDA-BUF 1 SDADDR:AT SDADDR:A @ ;
: SDA-PREV ( -- n ) 1 SDA-BUF -1 SDADDR:AT SDADDR:C @ ;
SDA-NEXT 40 T=
SDA-PREV 30 T=

\ A field narrower than a cell lies at its own bytes, aligned to its size, and
\ the accessors and AT follow those offsets: two u32 fields share a cell, a
\ store through one leaves the other, and the record strides 16 bytes. A cell
\ field after a u8 starts at the next cell.
STRUCTURE nd DERIVE addr FIELD p n FIELD a u32 FIELD b u32 ;STRUCTURE
1 TYPED-BUFFER ND-BUF nd
: ND-OFF ( ^u8 -- n ) PTR>N 0 ND-BUF PTR>N - ;
0 ND-BUF ND:P byte-view ND-OFF 0 T=
0 ND-BUF ND:A byte-view ND-OFF 8 T=
0 ND-BUF ND:B byte-view ND-OFF 12 T=
0 ND-BUF 1 ND:AT byte-view ND-OFF 16 T=
: ND-A-B ( -- n n )
   $11223344 0 ND-BUF ND:B !  $FFFFFFFF 0 ND-BUF ND:A !
   0 ND-BUF ND:A @  0 ND-BUF ND:B @ ;
ND-A-B $11223344 T= $FFFFFFFF T=
STRUCTURE ndc DERIVE addr FIELD c u8 FIELD d n ;STRUCTURE
1 TYPED-BUFFER NDC-BUF ndc
0 NDC-BUF NDC:D PTR>N 0 NDC-BUF PTR>N - 8 T=

\ the declared output type is the FIELD's type: a pointer field projects as
\ `^^u8` and nothing else, and a scalar field does not coerce.
s" SDAX1 ( ^sdaddr -- ^^u8 ) SDADDR:P" CHECK-QUIET-CANDIDATE! -1 T=
s" SDAX2 ( ^sdaddr -- ^n ) SDADDR:P" CHECK-QUIET-CANDIDATE! 0 T=
s" SDAX3 ( ^sdaddr -- ^n ) SDADDR:A" CHECK-QUIET-CANDIDATE! -1 T=
s" SDAX4 ( ^sdaddr -- ^r ) SDADDR:A" CHECK-QUIET-CANDIDATE! 0 T=
\ and the accessor of one family is not the accessor of another
s" STRUCTURE sdaddr2 DERIVE addr FIELD a n ;STRUCTURE" TEST-EVAL:RC 0 T=
s" SDAX5 ( ^sdaddr2 -- ^n ) SDADDR:A" CHECK-QUIET-CANDIDATE! 0 T=

\ a GENERIC family projects at the caller's instantiation
STRUCTURE sdagen<a>
   DERIVE addr
   FIELD v a
   FIELD k n
;STRUCTURE
1 TYPED-BUFFER SDAG-BUF sdagen<n>
: SDAG-W ( n n n -- ) {: vv:n kv:n i:n :} vv kv SDAGEN:MAKE i SDAG-BUF ! ;
: SDAG-V ( n -- n ) SDAG-BUF SDAGEN:V @ ;
77 88 0 SDAG-W
0 SDAG-V 77 T=
s" SDAG1 ( ^sdagen<a> -- ^a ) SDAGEN:V" CHECK-QUIET-CANDIDATE! -1 T=
s" SDAG2 ( ^sdagen<a> -- ^n ) SDAGEN:V" CHECK-QUIET-CANDIDATE! 0 T=

\ A family argument instantiates the accessor too, at the instance's layout:
\ K lies past a two-cell V.
STRUCTURE sdaw1 FIELD z n ;STRUCTURE                 \ one cell
STRUCTURE sdaw2 FIELD z n FIELD w n ;STRUCTURE       \ two cells
s" SDAW1 ( ^sdagen<sdaw1> -- ^sdaw1 ) SDAGEN:V" CHECK-QUIET-CANDIDATE! -1 T=
s" SDAW2 ( ^sdagen<sdaw2> -- ^n ) SDAGEN:K" CHECK-QUIET-CANDIDATE! -1 T=

\ `record-at` counts cells of the declared layout: a two-cell argument changes
\ the storage size and is rejected, a one-cell argument keeps it.
s" SDAW3 ( ^sdagen<sdaw2> n -- ^sdagen<sdaw2> ) record-at" CHECK-QUIET-CANDIDATE! 0 T=
s" SDAW4 ( ^sdagen<sdaw1> n -- ^sdagen<sdaw1> ) record-at" CHECK-QUIET-CANDIDATE! -1 T=
s" SDAW5 ( ^sdaddr n -- ^sdaddr ) record-at" CHECK-QUIET-CANDIDATE! -1 T=
\ off a layout pointee the plain row answers, and it is `cells +` on any pointer.
s" SDAW6 ( ^u8 n -- ^u8 ) record-at" CHECK-QUIET-CANDIDATE! -1 T=

\ D's offset reads t only through its alignment, at most a cell: a two-cell t
\ is taken. With s at u8 the offset follows t, so an open t is held to a cell.
STRUCTURE sds2<s,t> DERIVE addr FIELD a s FIELD d t ;STRUCTURE
: SDS2-D ( ^sds2<s,t> -- ^t ) SDS2:D ;
s" SDS2-STR ( ^sds2<n,str> -- ^str ) SDS2-D" CHECK-QUIET-CANDIDATE! -1 T=
: SDS2-U8 ( ^sds2<u8,t> -- ^t ) SDS2:D ;
s" SDS2-U8N ( ^sds2<u8,n> -- ^n ) SDS2-U8" CHECK-QUIET-CANDIDATE! -1 T=
s" SDS2-U8U ( ^sds2<u8,u32> -- ^u32 ) SDS2-U8" CHECK-QUIET-CANDIDATE! 0 T=
\ the wide instantiation itself stays a perfectly ordinary type: what is rejected
\ is the address surface over it, not the pointer.
s" SDAW7 ( ^sdagen<sdaw2> -- n ) drop 0" CHECK-QUIET-CANDIDATE! -1 T=

\ A field may hold an option of a multi-cell STRUCTURE: option's cell parameter
\ takes the layout-kind argument, as a variant payload's does. SOME and NONE go
\ through the generated accessor and read back by MATCH, and the fields around
\ the wide one keep their values. The options are built by words that declare
\ option<sdqpair>: a bare OPTION:NONE or OPTION:SOME inside a body stays the
\ open one-cell option<a> and does not meet the wide site.
STRUCTURE sdqpair FIELD x n FIELD y n ;STRUCTURE
: SDQ-ABSENT ( -- option<sdqpair> ) OPTION:NONE ;
: SDQ-PRESENT ( n n -- option<sdqpair> ) SDQPAIR:MAKE OPTION:SOME ;
: SDQ-OPEN ( option<sdqpair> -- n )
   MATCH option
      none OF -1 ENDOF
      some OF SDQPAIR:UNMAKE {: xv:n yv:n :} xv 100 * yv + ENDOF
   ;MATCH ;
s" STRUCTURE sdqrec DERIVE addr FIELD k n FIELD res option<sdqpair> FIELD z n ;STRUCTURE"
TEST-EVAL:RC 0 T=
s" 1 TYPED-BUFFER SDQ-BUF sdqrec" TEST-EVAL:RC 0 T=
s" : SDQ-INIT ( -- ) 11 SDQ-ABSENT 22 SDQREC:MAKE 0 SDQ-BUF ! ;" TEST-EVAL:RC 0 T=
s" : SDQ-SOME ( n n -- ) SDQ-PRESENT 0 SDQ-BUF SDQREC:RES ! ;" TEST-EVAL:RC 0 T=
s" : SDQ-NONE ( -- ) SDQ-ABSENT 0 SDQ-BUF SDQREC:RES ! ;" TEST-EVAL:RC 0 T=
s" : SDQ-READ ( -- n ) 0 SDQ-BUF SDQREC:RES @ SDQ-OPEN ;" TEST-EVAL:RC 0 T=
s" : SDQ-SIDES ( -- n ) 0 SDQ-BUF SDQREC:K @ 100 * 0 SDQ-BUF SDQREC:Z @ + ;" TEST-EVAL:RC 0 T=
s" SDQ-INIT SDQ-READ" TEST-EVAL:N -1 T=
s" 3 4 SDQ-SOME SDQ-READ" TEST-EVAL:N 304 T=
s" SDQ-SIDES" TEST-EVAL:N 1122 T=
s" SDQ-NONE SDQ-READ" TEST-EVAL:N -1 T=
s" SDQ-SIDES" TEST-EVAL:N 1122 T=
\ the same field without the addr surface
s" STRUCTURE sdqplain FIELD res option<sdqpair> ;STRUCTURE" TEST-EVAL:RC 0 T=

\ a field named like a generated member is rejected AT ITS OWN TOKEN, because the
\ generator would otherwise render a name it had already defined.
DECL-DIAG:PROSE
s" STRUCTURE sdabad DERIVE addr FIELD at n ;STRUCTURE" TEST-EVAL:RC 70 T=
s\" error[E-BAD-DECLARATION]: bad structure declaration `sdabad`\n" DECL-DIAG:HAS? TTRUE
s" at" s" field name is a generated member name" DECL-DIAG:CAUSE? TTRUE
s\"   = help: rename the field: under `DERIVE addr` the names `make`, `unmake`, `at`, `bytes`, `cells`," DECL-DIAG:HAS? TTRUE
DECL-DIAG:PROSE
s" STRUCTURE sdabad2 DERIVE addr FIELD make n ;STRUCTURE" TEST-EVAL:RC 70 T=
s\" error[E-BAD-DECLARATION]: bad structure declaration `sdabad2`\n" DECL-DIAG:HAS? TTRUE
s" make" s" field name is a generated member name" DECL-DIAG:CAUSE? TTRUE
s\"   = help: rename the field: under `DERIVE addr` the names `make`, `unmake`, `at`, `bytes`, `cells`," DECL-DIAG:HAS? TTRUE
DECL-DIAG:PROSE
s" STRUCTURE sdabad3 DERIVE addr FIELD cells n ;STRUCTURE" TEST-EVAL:RC 70 T=
s\" error[E-BAD-DECLARATION]: bad structure declaration `sdabad3`\n" DECL-DIAG:HAS? TTRUE
s" cells" s" field name is a generated member name" DECL-DIAG:CAUSE? TTRUE
s\"   = help: rename the field: under `DERIVE addr` the names `make`, `unmake`, `at`, `bytes`, `cells`," DECL-DIAG:HAS? TTRUE
\ without the addr surface the same names are ordinary fields
s" STRUCTURE sdaok FIELD at n FIELD cells n ;STRUCTURE" TEST-EVAL:RC 0 T=
\ and a family with no field has no address to take
DECL-DIAG:PROSE
s" STRUCTURE sdaempty DERIVE addr ;STRUCTURE" TEST-EVAL:RC 70 T=
s\" error[E-BAD-DECLARATION]: bad structure declaration `sdaempty`\n" DECL-DIAG:HAS? TTRUE
s" sdaempty" s" derived fields require a family with fields" DECL-DIAG:CAUSE? TTRUE
s\"   = help: add a `FIELD` to the structure, or drop `addr` and `init` from `DERIVE`\n" DECL-DIAG:HAS? TTRUE

\ the generated words are the family's own: a stray tail in its reserved
\ constructor package is still rejected, and an accessor cannot be undefined.
DECL-DIAG:PROSE
s" undefine SDADDR:A" TEST-EVAL:RC 70 T=
s" error[E-CTOR-PROTECTED]: `SDADDR:A`" DECL-DIAG:HAS? TTRUE
DECL-DIAG:PROSE
s" undefine SDADDR:AT" TEST-EVAL:RC 70 T=
s" error[E-CTOR-PROTECTED]: `SDADDR:AT`" DECL-DIAG:HAS? TTRUE

\ a PRIVATE family takes the private spelling, in the declaring package only.
package SDAPRIV
private
STRUCTURE hrec
   DERIVE addr
   FIELD x n
   FIELD y n
;STRUCTURE
1 TYPED-BUFFER HB hrec
: HW ( n n n -- ) {: xv:n yv:n i:n :} xv yv HREC-MAKE i HB ! ;
: HX ( n -- n ) HB HREC-X @ ;
: HY ( n -- n ) HB HREC-Y @ ;
: HNEXT ( n -- ^hrec ) HB 0 HREC-AT ;
s" HXI ( ^hrec -- ^n ) HREC-X" CHECK-QUIET-CANDIDATE! -1 T=   \ certifies HERE
public
: HGO ( -- n n n ) 5 6 0 HW 0 HX 0 HY HREC-BYTES ;
;package
SDAPRIV:HGO 16 T= 6 T= 5 T=

package SDAOTHER
private
\ The accessor name reaches nothing here: SDAP1 is rejected as an undefined word
\ (0), as its diagnostic says. Its signature names no private type, which would
\ be rejected too; SDAP2 rejects for that type.
DECL-DIAG:PROSE
s" SDAP1 ( n -- n ) HREC-X" CHECK-CANDIDATE! 0 T=
s\" error[E-UNDEFINED]: cannot find word `HREC-X`\n" DECL-DIAG:HAS? TTRUE
s\"  --> <input>:1:18\n" DECL-DIAG:HAS? TTRUE
s" SDAP2 ( ^SDAPRIV:hrec -- n ) drop 0" CHECK-QUIET-CANDIDATE! 0 T=
public
;package

\ A private family may derive eq and hash too, in the same private spelling.
package SDAPRIVDRV
private
STRUCTURE drec
   DERIVE eq DERIVE hash
   FIELD u n
;STRUCTURE
public
: DEQ ( -- bool ) 4 DREC-MAKE 4 DREC-MAKE DREC-EQ ;
: DNE ( -- bool ) 4 DREC-MAKE 5 DREC-MAKE DREC-EQ ;
: DHS ( -- bool ) 4 DREC-MAKE DREC-HASH 4 DREC-MAKE DREC-HASH = ;
;package
SDAPRIVDRV:DEQ TTRUE
SDAPRIVDRV:DNE TFALSE
SDAPRIVDRV:DHS TTRUE

\ a rejected addr declaration rolls the whole thing back, accessors included:
\ the name is free and re-declaring it publishes working words.
TYPE-FIELD:COUNT PFB !
DECL-DIAG:PROSE
s" STRUCTURE sdaroll DERIVE addr FIELD z n FIELD z n ;STRUCTURE" TEST-EVAL:RC 70 T=
s\" error[E-BAD-DECLARATION]: bad structure declaration `sdaroll`\n" DECL-DIAG:HAS? TTRUE
s" z" s" duplicate field name" DECL-DIAG:CAUSE? TTRUE
s\"   = help: give each field of the structure its own name\n" DECL-DIAG:HAS? TTRUE
TYPE-FIELD:COUNT PFB @ T=
s" STRUCTURE sdaroll DERIVE addr FIELD z n ;STRUCTURE" TEST-EVAL:RC 0 T=
s" SDAR1 ( ^sdaroll -- ^n ) SDAROLL:Z" CHECK-QUIET-CANDIDATE! -1 T=

\ A package's own `*`, RECORD-AT, `+` or `swap`, defined before a STRUCTURE with
\ DERIVE addr, captures none of the words it makes: each reads its own field
\ and AT element. Each is undefined before the storage, whose definer spells it.
package SDACAPM
: * ( n n -- n ) + ;
STRUCTURE cp DERIVE addr FIELD a n FIELD b n ;STRUCTURE
undefine *
2 TYPED-BUFFER CB cp
public
: GO ( -- n n n n )
   11 0 CB CP-A !  22 0 CB CP-B !  33 1 CB CP-A !  44 1 CB CP-B !
   0 CB 1 CP-AT CP-B @  0 CB CP-A @  CP-BYTES  CP-CELLS ;
;package
SDACAPM:GO 2 T= 16 T= 11 T= 44 T=

package SDACAPR
8 constant RECORD-AT
STRUCTURE cp DERIVE addr FIELD a n FIELD b n ;STRUCTURE
undefine RECORD-AT
2 TYPED-BUFFER CB cp
public
: GO ( -- n n n n )
   11 0 CB CP-A !  22 0 CB CP-B !  33 1 CB CP-A !  44 1 CB CP-B !
   0 CB 1 CP-AT CP-B @  0 CB CP-A @  CP-BYTES  CP-CELLS ;
;package
SDACAPR:GO 2 T= 16 T= 11 T= 44 T=

package SDACAPP
: + ( n n -- n ) - ;
STRUCTURE cp DERIVE addr FIELD a n FIELD b n ;STRUCTURE
undefine +
2 TYPED-BUFFER CB cp
public
: GO ( -- n n n n )
   11 0 CB CP-A !  22 0 CB CP-B !  33 1 CB CP-A !  44 1 CB CP-B !
   0 CB 1 CP-AT CP-B @  0 CB CP-A @  CP-BYTES  CP-CELLS ;
;package
SDACAPP:GO 2 T= 16 T= 11 T= 44 T=

package SDACAPS
: swap ( n n -- n n ) ;
STRUCTURE cp DERIVE addr FIELD a n FIELD b n ;STRUCTURE
undefine swap
2 TYPED-BUFFER CB cp
public
: GO ( -- n n n n )
   11 0 CB CP-A !  22 0 CB CP-B !  33 1 CB CP-A !  44 1 CB CP-B !
   0 CB 1 CP-AT CP-B @  0 CB CP-A @  CP-BYTES  CP-CELLS ;
;package
SDACAPS:GO 2 T= 16 T= 11 T= 44 T=

\ 16. OPAQUE is rejected after a field, twice, on a fieldless family, in an ENUM and
\     outside a package; each reject keeps the field entries at their mark and renders.
: REJ-MARK ( -- ) TYPE-FIELD:COUNT PFB ! ;
: REJ-SAME ( -- ) TYPE-FIELD:COUNT PFB @ T= ;
package SDOPQ
public
STRUCTURE obox OPAQUE FIELD x n FIELD y n ;STRUCTURE
;package

\ A private family may say OPAQUE too: the placement is already private, so the
\ clause changes nothing and is admitted.
package SDOPQPRIV
private
s" STRUCTURE opriv OPAQUE FIELD x n ;STRUCTURE" TEST-EVAL:RC 0 T=
public
;package

\ The definer rejects, each at its token, each with the field entries at their mark.
package SDOPQREJ
public
DECL-DIAG:PROSE
REJ-MARK
s" STRUCTURE olate FIELD x n OPAQUE ;STRUCTURE" TEST-EVAL:RC 70 T=
REJ-SAME
s\" error[E-BAD-DECLARATION]: bad structure declaration `olate`\n" DECL-DIAG:HAS? TTRUE
s" OPAQUE" s" header clause after the first field" DECL-DIAG:CAUSE? TTRUE
s\"   = help: move the `POLICY`, `DERIVE` and `OPAQUE` clauses before the first `FIELD`\n" DECL-DIAG:HAS? TTRUE
DECL-DIAG:PROSE
REJ-MARK
s" STRUCTURE otwice OPAQUE OPAQUE FIELD x n ;STRUCTURE" TEST-EVAL:RC 70 T=
REJ-SAME
s\" error[E-BAD-DECLARATION]: bad structure declaration `otwice`\n" DECL-DIAG:HAS? TTRUE
s" OPAQUE" s" a second OPAQUE clause in one declaration" DECL-DIAG:CAUSE? TTRUE
DECL-DIAG:PROSE
REJ-MARK
s" STRUCTURE obare OPAQUE ;STRUCTURE" TEST-EVAL:RC 70 T=
REJ-SAME
s\" error[E-BAD-DECLARATION]: bad structure declaration `obare`\n" DECL-DIAG:HAS? TTRUE
s" obare" s" opaque requires a family with fields" DECL-DIAG:CAUSE? TTRUE
s\"   = help: add a `FIELD` to the structure, or drop `OPAQUE`\n" DECL-DIAG:HAS? TTRUE
DECL-DIAG:PROSE
REJ-MARK
s" ENUM oshade OPAQUE VARIANT dark ;VARIANT ;ENUM" TEST-EVAL:RC 70 T=
REJ-SAME
s\" error[E-BAD-DECLARATION]: bad enum declaration `oshade`\n" DECL-DIAG:HAS? TTRUE
s" OPAQUE" s" unexpected token in enum declaration" DECL-DIAG:CAUSE? TTRUE
;package

\ Outside any package there is no private wordlist for the pair to land in: the
\ clause rejects before any name is checked, the loader goes on, the name is free.
DECL-DIAG:PROSE
REJ-MARK
s" STRUCTURE oloose OPAQUE FIELD x n ;STRUCTURE" TEST-EVAL:RC 70 T=
REJ-SAME
s\" error[E-BAD-DECLARATION]: bad structure declaration `oloose`\n" DECL-DIAG:HAS? TTRUE
s" OPAQUE" s" OPAQUE requires a family declared in a package" DECL-DIAG:CAUSE? TTRUE
s" STRUCTURE oloose FIELD x n ;STRUCTURE" TEST-EVAL:RC 0 T=

\ 17. What OPAQUE does: the family's generated words — MAKE/UNMAKE and every
\     DERIVE member — take section 13's private-family placement, bare
\     FAMILY-MEMBER in the declaring package's private wordlist, protected by
\     name, with no constructor namespace stamped; the type stays nameable from
\     any package and the declaration's own section is restored after
\     generation. A reject after generation retires the privately placed words.
package SDOPQ
public
STRUCTURE oaddr OPAQUE DERIVE addr FIELD x n FIELD y n ;STRUCTURE
STRUCTURE oeq OPAQUE DERIVE eq DERIVE hash FIELD u n ;STRUCTURE
STRUCTURE oinit OPAQUE DERIVE init FIELD a n FIELD b n ;STRUCTURE
: OAFTER ( -- n ) 8 ;                                 \ defined after generation: still public
: ORT ( n n -- n n ) OBOX-MAKE OBOX-UNMAKE ;          \ section 16's family, callable bare
: OEQT ( -- bool ) 4 OEQ-MAKE 4 OEQ-MAKE OEQ-EQ ;
: OEQF ( -- bool ) 4 OEQ-MAKE 5 OEQ-MAKE OEQ-EQ ;
: OHSH ( -- bool ) 4 OEQ-MAKE OEQ-HASH 4 OEQ-MAKE OEQ-HASH = ;
s" SDOI ( n n -- n n ) OBOX-MAKE OBOX-UNMAKE" CHECK-QUIET-CANDIDATE! -1 T=
s" SDOX ( ^oaddr -- ^n ) OADDR-X" CHECK-QUIET-CANDIDATE! -1 T=
s" SDON ( mut-view<a,b,c,init<d,oinit>> -- mut-view<a,b,c,init<d,oinit>> n ) OINIT-A@" CHECK-QUIET-CANDIDATE! -1 T=
private                                               \ the pair lives in the private wordlist
DECL-DIAG:PROSE
s" undefine OBOX-MAKE" TEST-EVAL:RC 70 T=           \ protected by name there
s" error[E-CTOR-PROTECTED]: `OBOX-MAKE`" DECL-DIAG:HAS? TTRUE
DECL-DIAG:PROSE
s" undefine OBOX-UNMAKE" TEST-EVAL:RC 70 T=
s" error[E-CTOR-PROTECTED]: `OBOX-UNMAKE`" DECL-DIAG:HAS? TTRUE
public
;package
11 22 SDOPQ:ORT 22 T= 11 T=
SDOPQ:OAFTER 8 T=
SDOPQ:OEQT TTRUE
SDOPQ:OEQF TFALSE
SDOPQ:OHSH TTRUE

\ Another package names the type and reaches none of the words, under any
\ spelling: the probe is rejected as an undefined word (0), as section 13's SDPO is.
package SDOPQOTHER
private
s" SDOO ( n n -- n n ) OBOX-MAKE OBOX-UNMAKE" CHECK-QUIET-CANDIDATE! 0 T=
s" SDOQ ( n n -- n n ) SDOPQ-OBOX:MAKE SDOPQ-OBOX:UNMAKE" CHECK-QUIET-CANDIDATE! 0 T=
s" SDOC ( n n -- n n ) SDOPQ:OBOX-MAKE SDOPQ:OBOX-UNMAKE" CHECK-QUIET-CANDIDATE! 0 T=
s" SDOE ( SDOPQ:oeq SDOPQ:oeq -- bool ) SDOPQ-OEQ:EQ" CHECK-QUIET-CANDIDATE! 0 T=
s" SDOA ( ^SDOPQ:oaddr -- ^n ) SDOPQ-OADDR:X" CHECK-QUIET-CANDIDATE! 0 T=
s" SDOB ( mut-view<a,b,c,init<d,SDOPQ:oinit>> -- mut-view<a,b,c,init<d,SDOPQ:oinit>> n ) OINIT-A@" CHECK-QUIET-CANDIDATE! 0 T=
s" SDOT ( SDOPQ:obox -- SDOPQ:obox )" CHECK-QUIET-CANDIDATE! -1 T=
public
;package

\ A reject after generation (DERIVE init rejects a non-canonical record at
\ commit, after MAKE/UNMAKE were placed privately) retires the privately
\ placed words: the name is free and re-declaring it works.
package SDOPQ
public
REJ-MARK
DECL-DIAG:PROSE
s" STRUCTURE oroll<a> OPAQUE DERIVE init FIELD value a FIELD tail n ;STRUCTURE" TEST-EVAL:RC 70 T=
s\" error[E-BAD-DECLARATION]: bad structure declaration `oroll`\n" DECL-DIAG:HAS? TTRUE
s" oroll" s" derive init requires a canonical fixed-cell record" DECL-DIAG:CAUSE? TTRUE
s\"   = help: drop `init` from `DERIVE`, or give every field a fixed cell width\n" DECL-DIAG:HAS? TTRUE
REJ-SAME
STRUCTURE oroll OPAQUE FIELD z n ;STRUCTURE
: ORR ( n -- n ) OROLL-MAKE OROLL-UNMAKE ;
;package
9 SDOPQ:ORR 9 T=

\ A reject inside generation: a private OCLASH-X already holds the name DERIVE
\ addr generates for field x, so the declaration rejects after its
\ MAKE/UNMAKE were placed. The colliding word still answers; once it is undefined
\ the same declaration succeeds and its pair round-trips.
package SDOPQ
private
: OCLASH-X ( -- n ) 77 ;
public
REJ-MARK
DECL-DIAG:PROSE
s" STRUCTURE oclash OPAQUE DERIVE addr FIELD x n ;STRUCTURE" TEST-EVAL:RC 70 T=
s\" error[E-BAD-DECLARATION]: bad structure declaration `oclash`\n" DECL-DIAG:HAS? TTRUE
s" oclash" s" generated declaration already defined" DECL-DIAG:CAUSE? TTRUE
REJ-SAME
private
OCLASH-X 77 T=
undefine OCLASH-X
public
STRUCTURE oclash OPAQUE DERIVE addr FIELD x n ;STRUCTURE
: OCR ( n -- n ) OCLASH-MAKE OCLASH-UNMAKE ;
;package
17 SDOPQ:OCR 17 T=

\ 18. BUFFER name N: N bytes inline from the next slot, in whole cells; the record
\     stays whole cells and the fields around the bytes keep theirs. The count
\     is a number literal or a constant's name, above 0, judged at declaration.
\     DERIVE addr answers the bytes as a `SPAN:span<u8>` of N bytes from the
\     field's address.
DECL-DIAG:PROSE                                       \ this section rejects too: keep the output clean
STRUCTURE sdbuf
   DERIVE addr
   FIELD a n
   BUFFER b 13
   FIELD c n
;STRUCTURE
1 TYPED-BUFFER SDB-BUF sdbuf

SDBUF:CELLS 4 T=                                      \ a, ceil(13 / CELL) for b, c
SDBUF:BYTES SDBUF:CELLS CELL * T=
: SDB-GAP ( -- n ) 0 SDB-BUF SDBUF:C NULL-PTR -  0 SDB-BUF SDBUF:A NULL-PTR -  - ;
SDB-GAP 3 CELL * T=                                   \ c lies 3 cells after a
: SDB-BYTES ( -- str ) 0 SDB-BUF SDBUF:B SPAN:$ ;
: SDB-N ( -- n ) 0 SDB-BUF SDBUF:B SPAN:LEN ;
SDB-N 13 T=
: SDB-AT ( -- n ) SDB-BYTES STR:DATA NULL-PTR -  0 SDB-BUF NULL-PTR - - ;
SDB-AT CELL T=                                        \ b starts one cell into the record
: SDB-W ( -- ) 5 0 0 6 SDBUF:MAKE 0 SDB-BUF ! ;      \ b's cells are MAKE's middle two
: SDB-FILL ( -- ) 255 0 SDB-BUF SDBUF:B SPAN:FILL ;
: SDB-LAST ( -- n ) SDB-BYTES STR:DATA 12 + c@ ;
SDB-W SDB-FILL
SDB-LAST 255 T=
0 SDB-BUF SDBUF:A @ 5 T=                              \ 13 bytes through b leave a and c
0 SDB-BUF SDBUF:C @ 6 T=

s" STRUCTURE sdbhex BUFFER b $10 ;STRUCTURE" TEST-EVAL:RC 0 T=
DECL-DIAG:PROSE
s" STRUCTURE sdbzero BUFFER b 0 ;STRUCTURE" TEST-EVAL:RC 70 T=
s\" error[E-BAD-DECLARATION]: bad structure declaration `sdbzero`\n" DECL-DIAG:HAS? TTRUE
s" 0" s" buffer byte count must be a number or a constant above 0" DECL-DIAG:CAUSE? TTRUE
s\"   = help: give the byte count as a number literal or a constant's name, as in `BUFFER bytes 16`; bind a computed size with `constant` first\n" DECL-DIAG:HAS? TTRUE
DECL-DIAG:PROSE
s" STRUCTURE sdbword BUFFER b many ;STRUCTURE" TEST-EVAL:RC 70 T=
s\" error[E-BAD-DECLARATION]: bad structure declaration `sdbword`\n" DECL-DIAG:HAS? TTRUE
s" many" s" buffer byte count must be a number or a constant above 0" DECL-DIAG:CAUSE? TTRUE
13 constant SDB-LEN
STRUCTURE sdbname
   DERIVE addr
   FIELD a n
   BUFFER b SDB-LEN
   FIELD c n
;STRUCTURE
1 TYPED-BUFFER SDB-NBUF sdbname
: SDB-NN ( -- n ) 0 SDB-NBUF SDBNAME:B SPAN:LEN ;
SDB-NN 13 T=
0 constant SDB-ZERO
variable SDB-VAR
: SDB-N13 ( -- n ) 13 ;
DECL-DIAG:PROSE
s" STRUCTURE sdbcz BUFFER b SDB-ZERO ;STRUCTURE" TEST-EVAL:RC 70 T=
s\" error[E-BAD-DECLARATION]: bad structure declaration `sdbcz`\n" DECL-DIAG:HAS? TTRUE
s" SDB-ZERO" s" buffer byte count must be a number or a constant above 0" DECL-DIAG:CAUSE? TTRUE
DECL-DIAG:PROSE
s" STRUCTURE sdbvar BUFFER b SDB-VAR ;STRUCTURE" TEST-EVAL:RC 70 T=
s\" error[E-BAD-DECLARATION]: bad structure declaration `sdbvar`\n" DECL-DIAG:HAS? TTRUE
s" SDB-VAR" s" buffer byte count must be a number or a constant above 0" DECL-DIAG:CAUSE? TTRUE
DECL-DIAG:PROSE
s" STRUCTURE sdbcolon BUFFER b SDB-N13 ;STRUCTURE" TEST-EVAL:RC 70 T=
s\" error[E-BAD-DECLARATION]: bad structure declaration `sdbcolon`\n" DECL-DIAG:HAS? TTRUE
s" SDB-N13" s" buffer byte count must be a number or a constant above 0" DECL-DIAG:CAUSE? TTRUE
\ A count name a used public shares with a global is rejected as a call of it.
package SDBPA
public
13 constant DREC
;package
using SDBPA
DECL-DIAG:PROSE
s" STRUCTURE sdbshadow BUFFER b DREC ;STRUCTURE" TEST-EVAL:RC 70 T=
s\" error[E-USING-SHADOW-GLOBAL]: `DREC` is both a global word and a public of used package `SDBPA`\n" DECL-DIAG:HAS? TTRUE
s" ^^^^ ambiguous here" DECL-DIAG:HAS? TTRUE
;using
DECL-DIAG:OFF

\ DERIVE eq, hash and init are each rejected with a buffer.
DECL-DIAG:PROSE
s" STRUCTURE sdbeq DERIVE eq FIELD a n BUFFER b 13 ;STRUCTURE" TEST-EVAL:RC 70 T=
s\" error[E-BAD-DECLARATION]: bad structure declaration `sdbeq`\n" DECL-DIAG:HAS? TTRUE
s" b" s" derive eq cannot compare a buffer" DECL-DIAG:CAUSE? TTRUE
s\"   = help: drop `eq` from `DERIVE`, or hold the bytes in `FIELD`s\n" DECL-DIAG:HAS? TTRUE
DECL-DIAG:PROSE
s" STRUCTURE sdbhash DERIVE hash BUFFER b 13 ;STRUCTURE" TEST-EVAL:RC 70 T=
s\" error[E-BAD-DECLARATION]: bad structure declaration `sdbhash`\n" DECL-DIAG:HAS? TTRUE
s" b" s" derive hash cannot hash a buffer" DECL-DIAG:CAUSE? TTRUE
s\"   = help: drop `hash` from `DERIVE`, or hold the bytes in `FIELD`s\n" DECL-DIAG:HAS? TTRUE
DECL-DIAG:PROSE
s" STRUCTURE sdbinit DERIVE init BUFFER b 13 ;STRUCTURE" TEST-EVAL:RC 70 T=
s\" error[E-BAD-DECLARATION]: bad structure declaration `sdbinit`\n" DECL-DIAG:HAS? TTRUE
s" sdbinit" s" derive init requires a canonical fixed-cell record" DECL-DIAG:CAUSE? TTRUE
s\"   = help: drop `init` from `DERIVE`, or give every field a fixed cell width\n" DECL-DIAG:HAS? TTRUE
\ DERIVE init names the first field narrower than whole cells.
DECL-DIAG:PROSE
s" STRUCTURE sdninit DERIVE init FIELD p n FIELD a u32 ;STRUCTURE" TEST-EVAL:RC 70 T=
s\" error[E-BAD-DECLARATION]: bad structure declaration `sdninit`\n" DECL-DIAG:HAS? TTRUE
s" sdninit" s" derive init requires every field to fill whole cells, and field `a` is `u32`, 4 bytes" DECL-DIAG:CAUSE? TTRUE
s\"   = help: give that field a cell-wide type, or drop `init` from `DERIVE`\n" DECL-DIAG:HAS? TTRUE
DECL-DIAG:PROSE
s" STRUCTURE sdbinit1 DERIVE init FIELD p n FIELD f bool ;STRUCTURE" TEST-EVAL:RC 70 T=
s" sdbinit1" s" derive init requires every field to fill whole cells, and field `f` is `bool`, 1 byte" DECL-DIAG:CAUSE? TTRUE

\ `buffer` is a clause keyword, so it names no family and no field.
DECL-DIAG:PROSE
s" STRUCTURE buffer FIELD a n ;STRUCTURE" TEST-EVAL:RC 70 T=
s\" error[E-BAD-DECLARATION]: bad structure declaration `buffer`\n" DECL-DIAG:HAS? TTRUE
s" buffer" s" reserved name" DECL-DIAG:CAUSE? TTRUE
s\"   = help: pick another name: a built-in type such as `n` cannot name a family\n" DECL-DIAG:HAS? TTRUE
DECL-DIAG:PROSE
s" STRUCTURE sdbfld FIELD buffer n ;STRUCTURE" TEST-EVAL:RC 70 T=
s\" error[E-BAD-DECLARATION]: bad structure declaration `sdbfld`\n" DECL-DIAG:HAS? TTRUE
s" buffer" s" reserved field name" DECL-DIAG:CAUSE? TTRUE
s\"   = help: rename the field: a declaration word such as `field` or a generated word such as `make`, `tag` or `eq` is taken\n" DECL-DIAG:HAS? TTRUE
DECL-DIAG:OFF

\ 19. A FIELD narrower than a cell takes its type's bytes at its alignment, and
\     the record's storage ends at the next whole cell past its last field:
\     BYTES, CELLS, `[type]` and a DYNAMIC-BUFFER's stride read that storage,
\     never the record's stack cells.
STRUCTURE sdnd DERIVE addr FIELD p n FIELD a u32 FIELD b u32 ;STRUCTURE
SDND:BYTES 16 T=
SDND:CELLS 2 T=
: SDND-TYPE ( -- n ) [type] sdnd width>n ;
SDND-TYPE 16 T=
DYNAMIC-BUFFER SDND-DB sdnd
2 SDND-DB-RESERVE
: SDND-STRIDE ( -- n ) 1 SDND-DB NULL-PTR -  0 SDND-DB NULL-PTR -  - ;
SDND-STRIDE 16 T=
SDND-DB-RELEASE
STRUCTURE sdnc DERIVE addr FIELD c u8 FIELD d n ;STRUCTURE
SDNC:BYTES 16 T=
SDNC:CELLS 2 T=

\ 20. `@` and `!` of a whole record in a compiled word move each field at its
\     place in the record's storage: a whole sdnd moves 16 bytes, two u32
\     fields in one cell, and leaves the element after it intact.
DYNAMIC-BUFFER SDND-MV sdnd
3 SDND-MV-RESERVE
: SDND-FILL ( -- )
   7 0 SDND-MV SDND:P !  $11223344 0 SDND-MV SDND:A !  $55667788 0 SDND-MV SDND:B !
   9 2 SDND-MV SDND:P !  $99 2 SDND-MV SDND:A !  $AA 2 SDND-MV SDND:B ! ;
: SDND-MOVE ( -- ) 0 SDND-MV @  1 SDND-MV ! ;
: SDND-FIELDS ( n -- n n n ) {: k:n :}
   k SDND-MV SDND:P @  k SDND-MV SDND:A @  k SDND-MV SDND:B @ ;
SDND-FILL SDND-MOVE
1 SDND-FIELDS $55667788 T= $11223344 T= 7 T=
2 SDND-FIELDS $AA T= $99 T= 9 T=
SDND-MV-RELEASE
\ An instance lays its fields at its argument's width: a whole sdbx<u32>
\ moves 16 bytes, c at 0, d at 4 and e at 8.
STRUCTURE sdbx<t> DERIVE addr FIELD c u8 FIELD d t FIELD e n ;STRUCTURE
DYNAMIC-BUFFER SDBX-MV sdbx<u32>
3 SDBX-MV-RESERVE
: SDBX-FILL ( -- )
   $AB 0 SDBX-MV SDBX:C c!  $11223344 0 SDBX-MV SDBX:D !  7 0 SDBX-MV SDBX:E !
   $CD 2 SDBX-MV SDBX:C c!  $55667788 2 SDBX-MV SDBX:D !  9 2 SDBX-MV SDBX:E ! ;
: SDBX-MOVE ( -- ) 0 SDBX-MV @  1 SDBX-MV ! ;
: SDBX-FIELDS ( n -- n n n ) {: k:n :}
   k SDBX-MV SDBX:C c@  k SDBX-MV SDBX:D @  k SDBX-MV SDBX:E @ ;
SDBX-FILL SDBX-MOVE
1 SDBX-FIELDS 7 T= $11223344 T= $AB T=
2 SDBX-FIELDS 9 T= $55667788 T= $CD T=
SDBX-MV-RELEASE
\ A record inside a record moves at its own place: a whole sdout moves 24
\ bytes, q at 0 and its sdnd at 8.
STRUCTURE sdout DERIVE addr FIELD q u16 FIELD in sdnd ;STRUCTURE
DYNAMIC-BUFFER SDOUT-MV sdout
3 SDOUT-MV-RESERVE
: SDOUT-FILL ( -- )
   $1234 0 SDOUT-MV SDOUT:Q !  7 0 SDOUT-MV SDOUT:IN SDND:P !
   $11223344 0 SDOUT-MV SDOUT:IN SDND:A !  $55667788 0 SDOUT-MV SDOUT:IN SDND:B !
   $5678 2 SDOUT-MV SDOUT:Q !  9 2 SDOUT-MV SDOUT:IN SDND:P !
   $99 2 SDOUT-MV SDOUT:IN SDND:A !  $AA 2 SDOUT-MV SDOUT:IN SDND:B ! ;
: SDOUT-MOVE ( -- ) 0 SDOUT-MV @  1 SDOUT-MV ! ;
: SDOUT-FIELDS ( n -- n n n n ) {: k:n :}
   k SDOUT-MV SDOUT:Q @  k SDOUT-MV SDOUT:IN SDND:P @
   k SDOUT-MV SDOUT:IN SDND:A @  k SDOUT-MV SDOUT:IN SDND:B @ ;
SDOUT-FILL SDOUT-MOVE
1 SDOUT-FIELDS $55667788 T= $11223344 T= 7 T= $1234 T=
2 SDOUT-FIELDS $AA T= $99 T= 9 T= $5678 T=
SDOUT-MV-RELEASE

\ 21. A bool FIELD takes its own byte, `[type] bool` is 1 and a TYPED-BUFFER
\     element keeps its cell. `!` writes $FF or 0; `@` reads a nonzero byte as -1.
STRUCTURE sdbo DERIVE addr FIELD s ^n FIELD d n FIELD p bool FIELD q bool FIELD r u32 ;STRUCTURE
SDBO:BYTES 24 T=
1 TYPED-BUFFER SDBO-BUF sdbo
: SDBO-OFF ( ^u8 -- n ) PTR>N 0 SDBO-BUF PTR>N - ;
0 SDBO-BUF SDBO:P byte-view SDBO-OFF 16 T=
0 SDBO-BUF SDBO:Q byte-view SDBO-OFF 17 T=
0 SDBO-BUF SDBO:R byte-view SDBO-OFF 20 T=
STRUCTURE sdbb DERIVE addr FIELD a bool FIELD b bool ;STRUCTURE
SDBB:BYTES 8 T=
: SDBOOL-TYPE ( -- n ) [type] bool width>n ;
SDBOOL-TYPE 1 T=
2 TYPED-BUFFER SDTB-BUF bool
: SDTB-STRIDE ( -- n ) 1 SDTB-BUF NULL-PTR -  0 SDTB-BUF NULL-PTR -  - ;
SDTB-STRIDE 8 T=
\ A field accessor in a compiled word, an inlined accessor word and the
\ top-level interpreter each move true and false.
: SDBO-FLAGS ( -- n n )
   true 0 SDBO-BUF SDBO:P !  false 0 SDBO-BUF SDBO:Q !
   0 SDBO-BUF SDBO:P @ bool>n  0 SDBO-BUF SDBO:Q @ bool>n ;
SDBO-FLAGS 0 T= -1 T=
: SDBO-P@ ( ^sdbo -- bool ) SDBO:P @ ;
: SDBO-P! ( bool ^sdbo -- ) SDBO:P ! ;
: SDBO-INLINED ( -- n n )
   false 0 SDBO-BUF SDBO-P!  0 SDBO-BUF SDBO-P@ bool>n
   true 0 SDBO-BUF SDBO-P!  0 SDBO-BUF SDBO-P@ bool>n ;
SDBO-INLINED -1 T= 0 T=
false 0 SDBO-BUF SDBO:P !  true 0 SDBO-BUF SDBO:Q !
0 SDBO-BUF SDBO:P @ bool>n 0 T=
0 SDBO-BUF SDBO:Q @ bool>n -1 T=
\ A whole sdbo moves its bools at their bytes, compiled and at top level.
DYNAMIC-BUFFER SDBO-MV sdbo
3 SDBO-MV-RESERVE
: SDBO-FILL ( -- )
   7 0 SDBO-MV SDBO:D !  true 0 SDBO-MV SDBO:P !  false 0 SDBO-MV SDBO:Q !
   $11223344 0 SDBO-MV SDBO:R ! ;
: SDBO-MOVE ( -- ) 0 SDBO-MV @  1 SDBO-MV ! ;
: SDBO-FIELDS ( n -- n n n n ) {: k:n :}
   k SDBO-MV SDBO:D @  k SDBO-MV SDBO:P @ bool>n
   k SDBO-MV SDBO:Q @ bool>n  k SDBO-MV SDBO:R @ ;
SDBO-FILL SDBO-MOVE
1 SDBO-FIELDS $11223344 T= 0 T= -1 T= 7 T=
0 SDBO-MV @  2 SDBO-MV !
2 SDBO-FIELDS $11223344 T= 0 T= -1 T= 7 T=
SDBO-MV-RELEASE
\ A store into a bool between two u8 fields leaves both.
STRUCTURE sdbu DERIVE addr FIELD a u8 FIELD f bool FIELD b u8 ;STRUCTURE
2 TYPED-BUFFER SDBU-BUF sdbu
: SDBU-SET ( bool -- n n n ) {: v:bool :}
   $AB 0 SDBU-BUF SDBU:A c!  $CD 0 SDBU-BUF SDBU:B c!  v 0 SDBU-BUF SDBU:F !
   0 SDBU-BUF SDBU:A c@  0 SDBU-BUF SDBU:F @ bool>n  0 SDBU-BUF SDBU:B c@ ;
true SDBU-SET $CD T= -1 T= $AB T=
false SDBU-SET $CD T= 0 T= $AB T=
\ `true xor` answers 0 only for a fetched -1, never a 1 or 255, so each fetch
\ below reads a byte of 1 as -1; a whole record's copy then writes it as $FF.
: SDBU-F ( -- bool ) 0 SDBU-BUF SDBU:F @ true xor ;
: SDBU-F@ ( ^sdbu -- bool ) SDBU:F @ ;
: SDBU-INLINED ( -- bool ) 0 SDBU-BUF SDBU-F@ true xor ;
: SDBU-WHOLE ( -- bool ) 0 SDBU-BUF @ SDBU:UNMAKE drop nip true xor ;
: SDBU-COPY ( -- ) 0 SDBU-BUF @  1 SDBU-BUF ! ;
1 0 SDBU-BUF SDBU:F byte-view c!
SDBU-F bool>n 0 T=
SDBU-INLINED bool>n 0 T=
0 SDBU-BUF SDBU:F @ true xor bool>n 0 T=
SDBU-WHOLE bool>n 0 T=
0 SDBU-BUF @ SDBU:UNMAKE drop nip true xor bool>n 0 T=
SDBU-COPY  1 SDBU-BUF SDBU:F byte-view c@ $FF T=
\ An undeclared cell's address, whose `@` and `!` move a fenced var a whole cell
\ wide, never reaches a pointer to bool, char, u16 or u32, whichever binds first.
variable SDB-RAW
create SDB-RAWB 16 allot
TYPED-VARIABLE SDB-TB bool
STRUCTURE sdbp16 DERIVE addr FIELD a u16 FIELD b u16 ;STRUCTURE
1 TYPED-BUFFER SDB-P16 sdbp16
: SDB-SET-FALSE ( ^bool -- ) false swap ! ;
: SDB-SET32 ( ^u32 -- ) drop ;
: SDB-SETC ( ^char -- ) drop ;
: SDB-SET8 ( ^u8 -- ) 65 swap c! ;
: SDB-TWO ( ^a ^a -- ) 2drop ;
: SDB-PUT ( a ^a -- ) ! ;
: SDB-PUT2 ( ^a a -- ) swap ! ;
: SDB-GET ( ^a -- a ) @ ;
: SDB-ID2 ( ^a a -- ^a a ) ;
: SDB-K ( width<a> a -- ) 2drop ;
: SDB-MKE ( width<a> a -- ) swap [: ! ;] MEM:WITH-RECORD ;
: SDB-SETUP SDB-RAW true over ! ;
\ The cell's address at a narrow pointer: directly, through a generic word in
\ either order, and out of an inferred effect.
s" SDBR3 ( -- ) SDB-RAW SDB-SET-FALSE" CHECK-QUIET-CANDIDATE! 0 T=
s" SDBR5 ( -- ) SDB-RAW SDB-SET32" CHECK-QUIET-CANDIDATE! 0 T=
s" SDBR6 ( -- ) SDB-RAW SDB-SETC" CHECK-QUIET-CANDIDATE! 0 T=
s" SDBR7 ( -- ) SDB-RAW SDB-TB SDB-TWO" CHECK-QUIET-CANDIDATE! 0 T=
s" SDBR8 ( -- ) SDB-TB SDB-RAW SDB-TWO" CHECK-QUIET-CANDIDATE! 0 T=
s" SDBR9 ( -- ) SDB-SETUP SDB-SET-FALSE" CHECK-QUIET-CANDIDATE! 0 T=
s" SDBR10 ( -- ) SDB-RAW true over ! SDB-SET-FALSE" CHECK-QUIET-CANDIDATE! 0 T=
\ A generic word whose variable is both the cell and a bool value.
s" SDBR17 ( -- ) true SDB-RAW SDB-PUT" CHECK-QUIET-CANDIDATE! 0 T=
s" SDBR18 ( -- ) SDB-RAW true SDB-PUT2" CHECK-QUIET-CANDIDATE! 0 T=
s" SDBR19 ( -- ) SDB-RAW true SDB-ID2 swap !" CHECK-QUIET-CANDIDATE! 0 T=
s" SDBR11 ( -- n ) SDB-RAW SDB-GET if 1 else 2 then" CHECK-QUIET-CANDIDATE! 0 T=
\ The call restarts, and its replayed rebind is judged again.
s" SDBR16 ( bool -- ) here swap SDB-ID2 2drop" CHECK-QUIET-CANDIDATE! 0 T=
\ A marked variable bound narrow after it met a fetched value, either order.
s" SDBR13 ( -- ) 0 SDB-P16 SDBP16:A SDB-RAW @ SDB-PUT2" CHECK-QUIET-CANDIDATE! 0 T=
s" SDBR14 ( -- ) [type] bool SDB-RAW @ SDB-MKE" CHECK-QUIET-CANDIDATE! 0 T=
s" SDBR15 ( -- ) SDB-RAW @ [type] bool swap SDB-MKE" CHECK-QUIET-CANDIDATE! 0 T=
\ Whole-cell moves, a byte use and a fetched value met by a bool.
s" SDBA1 ( -- n ) true SDB-RAW !  SDB-RAW @ if 1 else 2 then" CHECK-QUIET-CANDIDATE! -1 T=
s" SDBA2 ( -- ) SDB-RAWB SDB-SET8" CHECK-QUIET-CANDIDATE! -1 T=
s" SDBA6 ( -- ) [type] bool SDB-RAW @ SDB-K" CHECK-QUIET-CANDIDATE! -1 T=
s" SDBA7 ( -- ) SDB-RAW @ [type] bool swap SDB-K" CHECK-QUIET-CANDIDATE! -1 T=
: SDB-TWICE ( -- n )
   5 SDB-RAW !  SDB-RAW @ SDB-RAW !  true SDB-RAW !  SDB-RAW @ if 0 else 1 then ;
SDB-TWICE 0 T=
\ A `does>` clause's data cell is undeclared: `@` moves it whole into a bool,
\ but its address never reaches `^bool`.
s" : SDB-MKF create 0 , does> ( -- bool ) @ ;" TEST-EVAL:RC 0 T=
DECL-DIAG:PROSE
s" : SDB-MKN create 0 , does> ( -- ) SDB-SET-FALSE ;" TEST-EVAL:RC 70 T=
s" gives an undeclared cell, whose `@` and `!` move the whole cell, a narrower type"
DECL-DIAG:HAS? TTRUE
DECL-DIAG:OFF
\ Under `TRUSTED:` the data cell stays cell wide, and the help names the clause's fix.
DECL-DIAG:PROSE
s" TRUSTED: SDB-MKB ( -- ) create 0 , does> ( -- ^bool ) ;" TEST-EVAL:RC 70 T=
s" move the data field whole with `@` and `!`, or give it a cell-wide type, as `^n`, in place of `^bool`"
DECL-DIAG:HAS? TTRUE
DECL-DIAG:OFF
\ The help names the clause's fix when the data cell's var first joins a
\ generic's var, which the same call then binds to `bool`.
DECL-DIAG:PROSE
s" : SDB-MKG create 0 , does> ( -- ) SDB-TB SDB-TWO ;" TEST-EVAL:RC 70 T=
s" move the data field whole with `@` and `!`, or give it a cell-wide type, as `^n`, in place of `^bool`"
DECL-DIAG:HAS? TTRUE
DECL-DIAG:OFF
\ A bool stored through a `does>` clause writes its whole cell.
TYPED-VARIABLE SDB-MKS-AT ^n
: SDB-MKS create here SDB-MKS-AT !  -1 , does> ( bool -- ) ! ;
SDB-MKS SDB-S  false SDB-S
SDB-MKS-AT @ @ 0 T=
\ A bool's store writes its truth, so 256 out of an undeclared cell reads true:
\ at top level, compiled, as a record's field and through an inlined word.
variable SDB-F256
256 SDB-F256 !  SDB-F256 @ SDB-TB !  SDB-TB @ bool>n -1 T=
: SDB-TRUTH ( -- n ) 256 SDB-F256 !  SDB-F256 @ SDB-TB !  SDB-TB @ bool>n ;
SDB-TRUTH -1 T=
: SDB-TRUTH-REC ( -- n )
   256 SDB-F256 !  $AB SDB-F256 @ $CD SDBU:MAKE 0 SDBU-BUF !  0 SDBU-BUF SDBU:F @ bool>n ;
SDB-TRUTH-REC -1 T=
: SDB-PUT-TB ( bool -- ) SDB-TB ! ;
: SDB-TRUTH-IN ( -- n ) 256 SDB-F256 !  SDB-F256 @ SDB-PUT-TB  SDB-TB @ bool>n ;
SDB-TRUTH-IN -1 T=

\ MAKE takes one item per FIELD and one per buffer cell, and its effect holds
\ EFFECT-DEPTH-MAX at most: the clause that passes it is rejected.
package SDBIG
$10000 constant CAP            \ bytes: 2049 fields of 13 bytes and the head
create SRC CAP allot
TYPED-VARIABLE SRC-U len
: S+ ( str -- ) SRC CAP SRC-U BUF-APPEND ;
: S+C ( n -- ) SRC CAP SRC-U BUF-APPEND-C ;
: S+LETTER ( n -- ) 26 mod 97 + S+C ;
\ Field I is `fXYZ`, I in base 26 as three letters.
: S+FIELD ( n -- )
   {: i:n :}
   s"  FIELD f" S+
   i 676 / S+LETTER  i 26 / S+LETTER  i S+LETTER
   s"  n" S+ ;
public
: START ( str -- ) SRC-U BUF-RESET  S+ ;
: FIELDS ( str n -- )
   {: na:str k:n :}
   s" STRUCTURE " START  na S+
   k 0 ?do i S+FIELD loop ;
: SRC+ ( str -- ) S+ ;
: SRC-REP ( str n -- ) {: s:str k:n :} k 0 ?do s S+ loop ;
: SRC$ ( -- str ) SRC SRC-U @ LEN>N >str ;
;package

\ 2047 fields and one cell of bytes are exactly 2048 items.
s" sdbfull" 2047 SDBIG:FIELDS  s"  BUFFER b 8 ;STRUCTURE" SDBIG:SRC+
SDBIG:SRC$ TEST-EVAL:RC 0 T=
DECL-DIAG:PROSE
s" STRUCTURE sdbover FIELD a n BUFFER b 16377 ;STRUCTURE" TEST-EVAL:RC 70 T=
s\" error[E-BAD-DECLARATION]: bad structure declaration `sdbover`\n" DECL-DIAG:HAS? TTRUE
s" 16377" s" record takes more than 2048 items to make" DECL-DIAG:CAUSE? TTRUE
s\"   = help: split the record: MAKE takes one item per `FIELD` and one per buffer cell, at most 2048\n" DECL-DIAG:HAS? TTRUE
\ A count past the room is rejected before its cells are counted.
DECL-DIAG:PROSE
s" STRUCTURE sdbhuge BUFFER b $7FFFFFFFFFFFFFF0 ;STRUCTURE" TEST-EVAL:RC 70 T=
s\" error[E-BAD-DECLARATION]: bad structure declaration `sdbhuge`\n" DECL-DIAG:HAS? TTRUE
s" $7FFFFFFFFFFFFFF0" s" record takes more than 2048 items to make" DECL-DIAG:CAUSE? TTRUE
s\"   = help: split the record: MAKE takes one item per `FIELD` and one per buffer cell, at most 2048\n" DECL-DIAG:HAS? TTRUE
DECL-DIAG:PROSE
s" sdbmany" 2049 SDBIG:FIELDS  s"  ;STRUCTURE" SDBIG:SRC+
SDBIG:SRC$ TEST-EVAL:RC 70 T=
s\" error[E-BAD-DECLARATION]: bad structure declaration `sdbmany`\n" DECL-DIAG:HAS? TTRUE
s" fdau" s" record takes more than 2048 items to make" DECL-DIAG:CAUSE? TTRUE
s\"   = help: split the record: MAKE takes one item per `FIELD` and one per buffer cell, at most 2048\n" DECL-DIAG:HAS? TTRUE
\ A generated word whose effect is too deep to record has no signature text:
\ its rejection quotes none. SDGDEEP:MAKE takes 2047 `n` fields and one
\ `option<n>`, 2049 cells, one past EFFECT-DEPTH-MAX.
DECL-DIAG:PROSE
s" sdgdeep" 2047 SDBIG:FIELDS  s"  FIELD qopt option<n> ;STRUCTURE" SDBIG:SRC+
SDBIG:SRC$ TEST-EVAL:RC 70 T=
s\" error[E-BAD-STORED-SIGNATURE]: the signature of `SDGDEEP:MAKE` cannot be recorded\n" DECL-DIAG:HAS? TTRUE
s\"   = reason: effect too deep to record (more than 2048 levels)\n" DECL-DIAG:HAS? TTRUE
s" = signature:" DECL-DIAG:HAS? TFALSE
DECL-DIAG:OFF
\ A value of closed width is one cell of MAKE's effect: SDGFOLD:MAKE takes
\ 2047 `n` fields and `^a`, 2048 cells, and answers one.
: SDG-EFFECT$ ( str -- str )
   XREF-FIND MATCH nullable
      none OF s" " ENDOF
      some OF XREF:EFFECT$ ENDOF
   ;MATCH ;
s" sdgfold<a>" 2047 SDBIG:FIELDS  s"  FIELD p ^a ;STRUCTURE" SDBIG:SRC+
SDBIG:SRC$ TEST-EVAL:RC 0 T=
s" ( " SDBIG:START  s" n " 2047 SDBIG:SRC-REP  s" ^a -- sdgfold<a> ) stored a " SDBIG:SRC+
s" SDGFOLD:MAKE" SDG-EFFECT$ SDBIG:SRC$ STR:= TTRUE
\ A pointee's label holds its whole name, however long
\ (sdgtoscoped has a short one).
1000 constant SDGW-U
: SDGW-Q ( -- ) SDGW-U 7 - 0 ?do s" q" SDBIG:SRC+ loop ;
s" sdgwide" 0 SDBIG:FIELDS  SDGW-Q  s" <p> FIELD v read-view<p,p,u8> ;STRUCTURE" SDBIG:SRC+
SDBIG:SRC$ TEST-EVAL:RC 0 T=
DECL-DIAG:PROSE
s" sdgwideto<p> FIELD q ^sdgwide" 0 SDBIG:FIELDS  SDGW-Q  s" <p> ;STRUCTURE" SDBIG:SRC+
SDBIG:SRC$ TEST-EVAL:RC 70 T=
s" a pointer cannot reach `sdgwideqqqq" DECL-DIAG:HAS? TTRUE
s" qqqq`, which takes a scope or region" DECL-DIAG:HAS? TTRUE
7109 DECL-REJECT:REASON$ STR:LEN
s" a pointer cannot reach `" STR:LEN SDGW-U +  s" `, which takes a scope or region" STR:LEN + T=
DECL-DIAG:OFF
\ An application's arguments wait while a later one is read: the field type
\ `sdnest<n,sdnest<n,…n>>` nested 300 deep holds 300 at once.
s" STRUCTURE sdnest<a,b> DERIVE addr FIELD x a FIELD y b ;STRUCTURE" TEST-EVAL:RC 0 T=
300 constant SDNEST-K
: SDNEST-ARGS ( -- )
   SDNEST-K 0 ?do s" sdnest<n," SDBIG:SRC+ loop  s" n" SDBIG:SRC+
   SDNEST-K 0 ?do s" >" SDBIG:SRC+ loop ;
s" sdndeep DERIVE addr FIELD d " 0 SDBIG:FIELDS  SDNEST-ARGS  s"  ;STRUCTURE" SDBIG:SRC+
SDBIG:SRC$ TEST-EVAL:RC 0 T=
: SDND-GO ( n ^sdndeep -- n )
   dup >r SDNDEEP:D SDNEST:Y SDNEST:X !  r> SDNDEEP:D SDNEST:Y SDNEST:X @ ;
\ A buffer of it checks each nested instance once.
1 TYPED-BUFFER SDND-REC sdndeep
7 0 SDND-REC SDND-GO 7 T=
\ A cast over a family whose recursion grows its argument, alone or in a mutual
\ pair, ends.
s" package SDGROW STRUCTURE sdgrow<a> FIELD hd a FIELD tl ^sdgrow<^a> ;STRUCTURE private CAST: >G ( ^u8 -- ^sdgrow<n> ) ;package" TEST-EVAL:RC 0 T=
s" package SDGRM MUTUAL sdgra<a> sdgrb<b> STRUCTURE sdgra<a> FIELD x a FIELD n ^sdgrb<^a> ;STRUCTURE STRUCTURE sdgrb<b> FIELD y b FIELD n ^sdgra<[ b -- ]> ;STRUCTURE ;MUTUAL private CAST: >M ( ^u8 -- ^sdgra<n> ) ;package" TEST-EVAL:RC 0 T=
\ 5000 structures each hold the previous by value: a closed family's width
\ is its record's, so declaring one never walks the chain below it.
package SDCHAIN
5000 constant K
$40000 constant CAP            \ bytes: K declarations of at most 45 bytes
create SRC CAP allot
TYPED-VARIABLE SRC-U len
: S+ ( str -- ) SRC CAP SRC-U BUF-APPEND ;
: S+NAME ( n -- ) s" sdc" S+  FMT:INT$ S+ ;
: S+DECL ( n -- )
   {: i:n :}
   s" STRUCTURE " S+  i S+NAME  s"  FIELD x " S+
   i 1 - S+NAME  s"  ;STRUCTURE " S+ ;
public
: SRC$ ( -- str )
   SRC-U BUF-RESET  s" STRUCTURE sdc0 FIELD x n ;STRUCTURE " S+
   K 1 ?do i S+DECL loop
   SRC SRC-U @ LEN>N >str ;
;package
SDCHAIN:SRC$ TEST-EVAL:RC 0 T=

\ A declared type holds EFFECT-DEPTH-MAX levels, 2048: one per pointer, application
\ and name, two per quotation. The 2049th is rejected at its token, here `n`.
: SDLV-DEEP ( -- )
   SDBIG:SRC$ TEST-EVAL:RC 70 T=
   s" n" s" type nested too deep: at most 2048 levels" DECL-DIAG:CAUSE? TTRUE
   s\"   = help: declare an inner part as a type of its own (`NEWTYPE` or `STRUCTURE`) and use its name here\n"
   DECL-DIAG:HAS? TTRUE ;
: SDLV-CARETS ( str n str -- ) {: hs:str k:n ts:str :}
   hs SDBIG:START  s" ^" k SDBIG:SRC-REP  s" n" SDBIG:SRC+  ts SDBIG:SRC+ ;
DECL-DIAG:PROSE
s" STRUCTURE sdlvc FIELD p " 2047 s"  ;STRUCTURE" SDLV-CARETS
SDBIG:SRC$ TEST-EVAL:RC 0 T=
s" STRUCTURE sdlvcx FIELD p " 2048 s"  ;STRUCTURE" SDLV-CARETS SDLV-DEEP
DECL-DIAG:PROSE
s" ENUM sdlve VARIANT vee FIELD p " 2047 s"  ;VARIANT ;ENUM" SDLV-CARETS
SDBIG:SRC$ TEST-EVAL:RC 0 T=
s" ENUM sdlvex VARIANT vee FIELD p " 2048 s"  ;VARIANT ;ENUM" SDLV-CARETS SDLV-DEEP
DECL-DIAG:PROSE
s" NEWTYPE sdlvn " 2047 s" " SDLV-CARETS
SDBIG:SRC$ TEST-EVAL:RC 0 T=
s" NEWTYPE sdlvnx " 2048 s" " SDLV-CARETS SDLV-DEEP
DECL-DIAG:PROSE
s" SUMTYPE sdlvs VARIANT vee " 2047 s"  ;VARIANT ;SUMTYPE" SDLV-CARETS
SDBIG:SRC$ TEST-EVAL:RC 0 T=
s" SUMTYPE sdlvsx VARIANT vee " 2048 s"  ;VARIANT ;SUMTYPE" SDLV-CARETS SDLV-DEEP
\ MAKE's recorded effect holds a level per cell of the record, so `sdnest`
\ 1024 deep, 1025 cells wide, passes the limit there; this nests a one-cell family.
s" STRUCTURE sdlvbox<a> FIELD x a ;STRUCTURE" TEST-EVAL:RC 0 T=
: SDLV-BOXES ( str n -- ) {: hs:str k:n :}
   hs SDBIG:START  s" sdlvbox<" k SDBIG:SRC-REP  s" n" SDBIG:SRC+
   s" >" k SDBIG:SRC-REP  s"  ;STRUCTURE" SDBIG:SRC+ ;
DECL-DIAG:PROSE
s" STRUCTURE sdlva FIELD d " 2047 SDLV-BOXES
SDBIG:SRC$ TEST-EVAL:RC 0 T=
s" STRUCTURE sdlvax FIELD d " 2048 SDLV-BOXES SDLV-DEEP
\ A quotation is two levels, its `[` and its rows: 1023 of them hold `^n`.
: SDLV-QUOTS ( str n str -- ) {: hs:str k:n ts:str :}
   hs SDBIG:START  s" [ " k SDBIG:SRC-REP  ts SDBIG:SRC+
   s"  -- ]" k SDBIG:SRC-REP  s"  ;STRUCTURE" SDBIG:SRC+ ;
DECL-DIAG:PROSE
s" STRUCTURE sdlvq FIELD q " 1023 s" ^n" SDLV-QUOTS
SDBIG:SRC$ TEST-EVAL:RC 0 T=
s" STRUCTURE sdlvqx FIELD q " 1024 s" n" SDLV-QUOTS SDLV-DEEP
\ A sum nested to the limit keeps within the stack in every walk over it:
\ `option` 2047 deep is a type, words take and pass it, and a cell holds it.
DECL-DIAG:PROSE
s" require src/lib/adt/option.f NEWTYPE sdlvo " SDBIG:START
s" option<" 2047 SDBIG:SRC-REP  s" n" SDBIG:SRC+
s" >" 2047 SDBIG:SRC-REP
s"  : SDLVO-RT ( sdlvo -- sdlvo ) ;" SDBIG:SRC+
s"  : SDLVO-RT2 ( sdlvo -- sdlvo )" SDBIG:SRC+
s"  SDLVO-RT SDLVO-RT ;" SDBIG:SRC+
s"  TYPED-VARIABLE SDLVO-V sdlvo" SDBIG:SRC+
SDBIG:SRC$ TEST-EVAL:RC 0 T=
\ After 2047 pointers the `[` opens the 2048th level and its rows the 2049th.
DECL-DIAG:PROSE
s" STRUCTURE sdlvqp FIELD q " SDBIG:START  s" ^" 2047 SDBIG:SRC-REP
s" [ -- ] ;STRUCTURE" SDBIG:SRC+
SDBIG:SRC$ TEST-EVAL:RC 70 T=
s" [" s" type nested too deep: at most 2048 levels" DECL-DIAG:CAUSE? TTRUE
DECL-DIAG:OFF

T-REPORT
