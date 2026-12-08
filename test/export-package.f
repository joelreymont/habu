\ export-package.f - interpret-level `EXPORT` in fresh child engines. Inside an
\ open package's public section it publishes an existing word under its own
\ tail; outside a package it is rejected. A package's `global` section defines
\ bare global words whose bodies call the package's private words.

\ Run: bin/hb --load test/export-package.f </dev/null

require src/lib/error.f
require src/lib/string.f
require src/lib/test/assert.f
require src/lib/memory.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/process.f
require src/lib/test/ending.f
require src/lib/engine-candidate.f
require src/lib/process-command.f
require src/lib/time.f

variable XPK-ROOT-U
variable XPK-CHILD-U
variable XPK-PROG-U
variable XPK-OUT-U
variable XPK-ERR-U
variable XPK-EXITED                 \ bool: child completed by exit
variable XPK-RC

create XPK-ROOT-BUF PATH-CAP allot
create XPK-CHILD-BUF PATH-CAP allot
create XPK-PROG-BUF PATH-CAP allot
DYNAMIC-BUFFER XPK-OUT u8           \ the last child's streams, kept past its command
DYNAMIC-BUFFER XPK-ERR u8

: XPK-COPY! ( str ^u8 ^n -- ) {: src:str dst:^ lenp:^ :}
   src STR:LEN PATH-CAP > if E-FS-CAPACITY throw then
   src STR:DATA dst src STR:LEN BYTE-COPY
   src STR:LEN lenp ! ;

: XPK-ROOT ( -- str )   XPK-ROOT-BUF XPK-ROOT-U @ >str ;
: XPK-CHILD ( -- str )  XPK-CHILD-BUF XPK-CHILD-U @ >str ;
: XPK-PROG ( -- str )   XPK-PROG-BUF XPK-PROG-U @ >str ;
: XPK-OUT$ ( -- str )   0 XPK-OUT XPK-OUT-U @ >str ;
: XPK-ERR$ ( -- str )   0 XPK-ERR XPK-ERR-U @ >str ;

: XPK-LF ( -- )   10 SB-APPEND-C ;

: XPK-LINE ( str -- )   SB-APPEND XPK-LF ;

\ --- forge programs -----------------------------------------------------------
\ Child exits: a primitive source, a trusted primitive and a top-level EXPORT
\ 70 with their records; a sealed package's private word 70.

: XPK-SRC-PKG ( -- )                          \ shared source package XA with XA:W
   s" package XA" XPK-LINE
   s" public" XPK-LINE
   s" : W ( n -- n ) 2 * ;" XPK-LINE
   s" ;package" XPK-LINE ;

: XPK-OK-FORGE$ ( -- str )               \ dual-name execution + checked callers
   SB-RESET
   XPK-SRC-PKG
   s" package XB" XPK-LINE
   s" public" XPK-LINE
   s" EXPORT XA:W" XPK-LINE
   s" ;package" XPK-LINE
   s" : U1 ( n -- n ) XB:W ;" XPK-LINE
   s" : U2 ( n -- n ) XA:W ;" XPK-LINE
   s" 7 XA:W . cr" XPK-LINE
   s" 7 XB:W . cr" XPK-LINE
   s" 5 U1 . cr" XPK-LINE
   s" 5 U2 . cr" XPK-LINE
   SB$ ;

: XPK-TOP-FORGE$ ( -- str )              \ top-level EXPORT rejects
   SB-RESET
   s" : SQ ( n -- n ) dup * ;" XPK-LINE
   s" EXPORT SQ" XPK-LINE
   SB$ ;

: XPK-UNDEF-FORGE$ ( -- str )            \ undefined source rejects
   SB-RESET
   s" package XB" XPK-LINE
   s" public" XPK-LINE
   s" EXPORT NOSUCH-EXPORT-SRC" XPK-LINE
   s" ;package" XPK-LINE
   SB$ ;

: XPK-NONAME-FORGE$ ( -- str )           \ EXPORT with no name rejects
   SB-RESET
   s" package XB" XPK-LINE
   s" public" XPK-LINE
   s" EXPORT" XPK-LINE
   SB$ ;

: XPK-DUP-FORGE$ ( -- str )              \ second export of the same tail rejects
   SB-RESET
   XPK-SRC-PKG
   s" package XB" XPK-LINE
   s" public" XPK-LINE
   s" EXPORT XA:W" XPK-LINE
   s" EXPORT XA:W" XPK-LINE
   s" ;package" XPK-LINE
   SB$ ;

: XPK-SELF-FORGE$ ( -- str )             \ self-export in the same section rejects
   SB-RESET
   s" package XB" XPK-LINE
   s" public" XPK-LINE
   s" : SW ( -- n ) 1 ;" XPK-LINE
   s" EXPORT SW" XPK-LINE
   s" ;package" XPK-LINE
   SB$ ;

: XPK-PRIM-FORGE$ ( -- str )             \ primitive source rejects (E-EXPORT-PRIM)
   SB-RESET
   s" package XB" XPK-LINE
   s" public" XPK-LINE
   s" EXPORT dup" XPK-LINE
   s" ;package" XPK-LINE
   SB$ ;

: XPK-STR-PRIM-FORGE$ ( -- str )         \ STR's exports of its primitives
   SB-RESET
   S\" : P ( -- n n ) s\" abc\" STR:LEN" XPK-LINE
   S\"    s\" abc\" STR:DATA c@ ;" XPK-LINE
   s" P . ." XPK-LINE
   SB$ ;

: XPK-DBASE-FORGE$ ( str -- str ) {: s:str :}   \ the line s alone
   SB-RESET  s XPK-LINE  SB$ ;

: XPK-SEALED-FORGE$ ( str -- str ) {: w:str :}   \ exports the engine's private word w
   SB-RESET
   s" package P" XPK-LINE
   s" private" XPK-LINE
   s" EXPORT " SB-APPEND  w XPK-LINE
   s" ;package" XPK-LINE
   SB$ ;

: XPK-DECLARATIONS-FORGE$ ( -- str )     \ TWO given a false effect through the checker's table
   SB-RESET
   s" package P" XPK-LINE
   s" : TWO ( -- n ) 2 ;" XPK-LINE
   s" CAST: >ROW ( n -- [ str str -- bool ] )" XPK-LINE
   s" : GO ( -- )" XPK-LINE
   S\"    s\" TWO\" s\" -- n n\"" XPK-LINE
   s"    CHECKER-REG:DECLARATIONS CHECKER-OWNER-ABI:TRUST-DECL-OFF +" XPK-LINE
   s"    @ >ROW execute drop ;" XPK-LINE
   s" GO" XPK-LINE
   s" : USE ( -- n ) TWO + ;" XPK-LINE
   s" USE ." XPK-LINE
   s" ;package" XPK-LINE
   SB$ ;

: XPK-EFFECT-CELL-FORGE$ ( -- str )
   SB-RESET
   s" : F ( -- n ) BODY-ITEMS:EFFECT-CELL ;" XPK-LINE
   SB$ ;

: XPK-PRIVATE-WL-FORGE$ ( -- str )       \ runs CHECK's private word, which trusts TWO as -- n n
   SB-RESET
   s" package P" XPK-LINE
   s" : TWO ( -- n ) 2 ;" XPK-LINE
   s" CAST: >ROW ( n -- [ str str -- bool ] )" XPK-LINE
   S\" : GO ( -- ) s\" TWO\" s\" -- n n\" s\" TRUST-DECL-REJECTED?\" s\" CHECK\" XREF-PRIVATE-WL search-wl >ROW execute drop ;" XPK-LINE
   s" GO" XPK-LINE
   s" : USE ( -- n ) TWO + ;" XPK-LINE
   s" USE ." XPK-LINE
   SB$ ;

: XPK-PKG-PRIVATE-FORGE$ ( -- str )       \ the same through a package record's private wid
   SB-RESET
   s" package P" XPK-LINE
   s" : TWO ( -- n ) 2 ;" XPK-LINE
   s" CAST: >ROW ( n -- [ str str -- bool ] )" XPK-LINE
   S\" : GO ( -- ) s\" TWO\" s\" -- n n\" s\" TRUST-DECL-REJECTED?\" s\" CHECK\" BOOT:NAMESPACE-WL XREF-FIND-WL XREF-PKG-PRIVATE search-wl >ROW execute drop ;" XPK-LINE
   s" GO" XPK-LINE
   s" : USE ( -- n ) TWO + ;" XPK-LINE
   s" USE ." XPK-LINE
   SB$ ;

: XPK-JUDGED-FORGE$ ( -- str )           \ a word the checker judges (E-EXPORT-PRIM)
   SB-RESET
   s" package XB" XPK-LINE
   s" public" XPK-LINE
   s" EXPORT execute" XPK-LINE
   s" ;package" XPK-LINE
   SB$ ;

: XPK-KEYWORD-FORGE$ ( -- str )          \ a top-level keyword (E-EXPORT-UNDEFINED)
   SB-RESET
   s" package XB" XPK-LINE
   s" public" XPK-LINE
   s" EXPORT public" XPK-LINE
   s" ;package" XPK-LINE
   SB$ ;

: XPK-PARSER-FORGE$ ( -- str )           \ a top-level parser (E-EXPORT-UNDEFINED)
   SB-RESET
   s" package XB" XPK-LINE
   s" public" XPK-LINE
   s" EXPORT XB:char" XPK-LINE
   s" ;package" XPK-LINE
   SB$ ;

\ U's public NAME, exported bare from a package under `using U`.
: XPK-USED-FORGE$ ( str -- str ) {: s:str :}
   SB-RESET
   s" package U" XPK-LINE
   s" public" XPK-LINE
   s" : " SB-APPEND  s SB-APPEND  s"  ( -- n ) 7 ;" XPK-LINE
   s" ;package" XPK-LINE
   s" using U" XPK-LINE
   s" package XP" XPK-LINE
   s" public" XPK-LINE
   s" EXPORT " SB-APPEND  s XPK-LINE
   s" ;package" XPK-LINE
   s" ;using" XPK-LINE
   SB$ ;

\ The part U's public XW, exported bare from its parent XPA under `using U`.
: XPK-PART-FORGE$ ( -- str )
   SB-RESET
   s" package XPA" XPK-LINE
   s" private package U" XPK-LINE
   s" public : XW ( -- n ) 7 ;" XPK-LINE
   s" ;package" XPK-LINE
   s" using U" XPK-LINE
   s" public EXPORT XW" XPK-LINE
   s" ;using" XPK-LINE
   s" ;package" XPK-LINE
   SB$ ;

\ Top-level U's public XW, exported bare from XPH, whose part U hides U.
: XPK-HIDDEN-FORGE$ ( -- str )
   SB-RESET
   s" package U public : XW ( -- n ) 9 ; ;package" XPK-LINE
   s" using U" XPK-LINE
   s" package XPH private package U public : ZW ( -- n ) 7 ; ;package" XPK-LINE
   s" using U public EXPORT XW ;using" XPK-LINE
   s" ;package" XPK-LINE
   s" ;using" XPK-LINE
   SB$ ;

\ An export whose source does not resolve, after a private STRUCTURE.
: XPK-STRUCT-FORGE$ ( -- str )
   SB-RESET
   s" package QX public : OTHER ( -- ) ; ;package" XPK-LINE
   s" package QC private" XPK-LINE
   s" STRUCTURE box FIELD x n ;STRUCTURE" XPK-LINE
   s" EXPORT QX:BOX-MAKE" XPK-LINE
   s" ;package" XPK-LINE
   SB$ ;

\ XUP:F's signature names a type only `evaluate` makes; XUQ exports it.
: XPK-UNSEEN-FORGE$ ( -- str )
   SB-RESET
   S\" s\" STRUCTURE xuz FIELD a n ;STRUCTURE\" evaluate" XPK-LINE
   s" package XUP public : F ( ^xuz -- ) drop ; ;package" XPK-LINE
   s" package XUQ public EXPORT XUP:F ;package" XPK-LINE
   s" ' XUQ:F drop" XPK-LINE
   SB$ ;

\ As XPK-UNSEEN-FORGE$, with F in XUS's part XUP, called before XUS exports it.
: XPK-UNSEEN-PART-FORGE$ ( -- str )
   SB-RESET
   S\" s\" STRUCTURE xuz FIELD a n ;STRUCTURE\" evaluate" XPK-LINE
   s" package XUS private" XPK-LINE
   s" package XUP public : F ( ^xuz -- ) drop ; ;package" XPK-LINE
   s" public : H ( ^xuz -- ) XUP:F ;" XPK-LINE
   s" EXPORT XUP:F" XPK-LINE
   s" ;package" XPK-LINE
   s" ' XUS:F drop" XPK-LINE
   SB$ ;

\ As XPK-UNSEEN-FORGE$, with F a private word of XUV, which is not sealed.
: XPK-UNSEEN-PRIVATE-FORGE$ ( -- str )
   SB-RESET
   S\" s\" STRUCTURE xuz FIELD a n ;STRUCTURE\" evaluate" XPK-LINE
   s" package XUV : F ( ^xuz -- ) drop ; ;package" XPK-LINE
   s" package XUW public EXPORT XUV:F ;package" XPK-LINE
   s" ' XUW:F drop" XPK-LINE
   SB$ ;

\ A keyword tail names no word, even after `evaluate` may have defined some.
: XPK-UNSEEN-KEYWORD-FORGE$ ( -- str )
   SB-RESET
   S\" package XUK public s\" 1 drop\" evaluate ;package" XPK-LINE
   s" package XUL public EXPORT XUK:if ;package" XPK-LINE
   SB$ ;

\ `host` may name a word, so an evaluated one exports.
: XPK-UNSEEN-HOST-FORGE$ ( -- str )
   SB-RESET
   S\" s\" : host ( -- n ) 1 ;\" evaluate" XPK-LINE
   s" package XUH public EXPORT host ;package" XPK-LINE
   s" XUH:host . cr" XPK-LINE
   SB$ ;

\ As XPK-UNSEEN-PRIVATE-FORGE$, with XUX sealed.
: XPK-UNSEEN-SEALED-FORGE$ ( -- str )
   SB-RESET
   S\" s\" STRUCTURE xuz FIELD a n ;STRUCTURE\" evaluate" XPK-LINE
   s" package XUX : F ( ^xuz -- ) drop ; seal-package ;package" XPK-LINE
   s" package XUY public EXPORT XUX:F ;package" XPK-LINE
   SB$ ;

: XPK-CREATE-FORGE$ ( -- str )           \ a primitive spelled as a keyword (E-EXPORT-PRIM)
   SB-RESET
   s" package XB" XPK-LINE
   s" public" XPK-LINE
   s" EXPORT create" XPK-LINE
   s" ;package" XPK-LINE
   SB$ ;

: XPK-PRIVATE-PRIM-FORGE$ ( -- str )      \ a primitive private to other packages is not found (E-EXPORT-UNDEFINED)
   SB-RESET
   s" package TICK-ALIAS" XPK-LINE
   s" public" XPK-LINE
   s" EXPORT patch32" XPK-LINE
   s" ;package" XPK-LINE
   SB$ ;

: XPK-DECL-EXPORT-FORGE$ ( -- str )      \ a declaration rejects (E-EXPORT-UNSAFE)
   SB-RESET
   s" package XD" XPK-LINE
   s" public" XPK-LINE
   s" EXPORT ENUM" XPK-LINE
   s" ;package" XPK-LINE
   SB$ ;

: XPK-PRIV-FORGE$ ( -- str )             \ an unsealed package's private word
   SB-RESET
   s" package XA" XPK-LINE
   s" : PW ( -- n ) 73 ;" XPK-LINE
   s" ;package" XPK-LINE
   s" package XB" XPK-LINE
   s" EXPORT XA:PW" XPK-LINE
   s" public" XPK-LINE
   s" : TAKE ( -- n ) PW ;" XPK-LINE
   s" ;package" XPK-LINE
   s" XB:TAKE . cr" XPK-LINE
   SB$ ;

: XPK-DATA-FORGE$ ( -- str )             \ a data record is never internal
   SB-RESET
   s" 42 constant K package P public export K ;package P:K ." XPK-LINE
   SB$ ;

\ Re-exporting a generated constructor (closed but callable) under a second
\ public name is allowed, a checked caller through the alias compiles, and the
\ alias inherits DNAME-WIDE.
: XPK-CTOR-FORGE$ ( -- str )
   SB-RESET
   s" SUMTYPE xpw" XPK-LINE
   s"   VARIANT ok n ;VARIANT" XPK-LINE
   s" ;SUMTYPE" XPK-LINE
   s" package XC" XPK-LINE
   s" public" XPK-LINE
   s" EXPORT xpw:ok" XPK-LINE
   s" ;package" XPK-LINE
   s" : MK ( n -- xpw ) XC:ok ;" XPK-LINE
   S\" s\" ctor-alias-ok\" type cr" XPK-LINE
   SB$ ;

: XPK-CTOR-WIDE-SRC-FORGE$ ( -- str )    \ interpret gate on the SOURCE ctor
   SB-RESET
   s" SUMTYPE xpw" XPK-LINE
   s"   VARIANT ok n ;VARIANT" XPK-LINE
   s" ;SUMTYPE" XPK-LINE
   s" 1 xpw:ok" XPK-LINE
   S\" s\" ran-wide\" type cr" XPK-LINE
   s" dup" XPK-LINE
   SB$ ;

: XPK-CTOR-WIDE-ALIAS-FORGE$ ( -- str )  \ interpret gate on the ALIAS
   SB-RESET
   s" SUMTYPE xpw" XPK-LINE
   s"   VARIANT ok n ;VARIANT" XPK-LINE
   s" ;SUMTYPE" XPK-LINE
   s" package XC" XPK-LINE
   s" public" XPK-LINE
   s" EXPORT xpw:ok" XPK-LINE
   s" ;package" XPK-LINE
   s" 1 XC:ok" XPK-LINE
   S\" s\" ran-wide\" type cr" XPK-LINE
   s" dup" XPK-LINE
   SB$ ;

\ PKG's private P-HELP stays private; its global P-GLOBAL is bare.
: XPK-GLOBAL-PKG ( -- )
   s" package PKG" XPK-LINE
   s" : P-HELP ( -- n ) 42 ;" XPK-LINE
   s" global" XPK-LINE
   s" : P-GLOBAL ( -- n ) P-HELP ;" XPK-LINE
   s" ;package" XPK-LINE ;

: XPK-GLOBAL-FORGE$ ( -- str )
   SB-RESET XPK-GLOBAL-PKG
   s" P-GLOBAL . cr" XPK-LINE
   SB$ ;

\ The package, then the line s.
: XPK-GLOBAL-AFTER$ ( str -- str ) {: s:str :}
   SB-RESET XPK-GLOBAL-PKG  s XPK-LINE  SB$ ;

: XPK-GLOBAL-OUTSIDE$ ( -- str )
   SB-RESET
   s" global" XPK-LINE
   s" : P-GLOBAL ( -- n ) 1 ;" XPK-LINE
   SB$ ;

: XPK-END-PACKAGE-OUTSIDE$ ( -- str )
   SB-RESET  s" ;package" XPK-LINE  SB$ ;

: XPK-EVAL-OPEN$ ( -- str )
   SB-RESET
   S\" s\" package XQ\" evaluate : XD ( -- n ) 1 ; ;package 1 . cr" XPK-LINE
   SB$ ;

: XPK-EVAL-PUBLIC$ ( -- str )
   SB-RESET
   S\" s\" package XQ\" evaluate" XPK-LINE
   s" public" XPK-LINE
   s" : XD ( -- n ) 1 ;" XPK-LINE
   s" ;package" XPK-LINE
   s" XQ:XD . cr" XPK-LINE
   SB$ ;

\ A global section after seal-package: its body would bind the sealed private.
: XPK-GLOBAL-SEALED$ ( -- str )
   SB-RESET
   s" package P" XPK-LINE
   s" private" XPK-LINE
   s" : HID ( -- n ) 9 ;" XPK-LINE
   s" seal-package" XPK-LINE
   s" global" XPK-LINE
   s" : LATE ( -- n ) HID ;" XPK-LINE
   s" ;package" XPK-LINE
   s" LATE . cr" XPK-LINE
   SB$ ;

\ A STRUCTURE in a sealed package's global section.
: XPK-SEALED-STRUCTURE$ ( -- str )
   SB-RESET
   s" package P" XPK-LINE
   s" private" XPK-LINE
   s" STRUCTURE pcell FIELD v n ;STRUCTURE" XPK-LINE
   s" seal-package" XPK-LINE
   s" global" XPK-LINE
   s" STRUCTURE gbox FIELD c pcell ;STRUCTURE" XPK-LINE
   s" ;package" XPK-LINE
   SB$ ;

\ A DEFTYPE over a base in a sealed package's private section.
: XPK-SEALED-DEFTYPE$ ( -- str )
   SB-RESET
   s" package P" XPK-LINE
   s" private" XPK-LINE
   s" seal-package" XPK-LINE
   s" DEFTYPE GDT n" XPK-LINE
   s" ;package" XPK-LINE
   SB$ ;

\ A DEFTYPE without a base in a sealed package's private section.
: XPK-SEALED-DEFTYPE-BARE$ ( -- str )
   SB-RESET
   s" package P" XPK-LINE
   s" private" XPK-LINE
   s" seal-package" XPK-LINE
   s" DEFTYPE GDU" XPK-LINE
   s" ;package" XPK-LINE
   SB$ ;

\ A STRUCTURE whose header does not parse, in a sealed package's global section.
: XPK-SEALED-PARAM$ ( -- str )
   SB-RESET
   s" package P" XPK-LINE
   s" private" XPK-LINE
   s" seal-package" XPK-LINE
   s" global" XPK-LINE
   s" STRUCTURE gbx<a FIELD v n ;STRUCTURE" XPK-LINE
   s" ;package" XPK-LINE
   SB$ ;

\ A qualified name defined in a sealed package's private section.
: XPK-SEALED-QUALIFIED$ ( -- str )
   SB-RESET
   s" package P" XPK-LINE
   s" private" XPK-LINE
   s" : HID ( -- n ) 9 ;" XPK-LINE
   s" seal-package" XPK-LINE
   s" : Q:LATE ( -- n ) HID ;" XPK-LINE
   s" ;package" XPK-LINE
   s" Q:LATE . cr" XPK-LINE
   SB$ ;

\ A sealed package's part B, then the line s in B's global section.
: XPK-SEALED-PART$ ( str -- str ) {: s:str :}
   SB-RESET
   s" package U" XPK-LINE
   s" public" XPK-LINE
   s" : UW ( -- n ) 3 ;" XPK-LINE
   s" ;package" XPK-LINE
   s" package P" XPK-LINE
   s" private" XPK-LINE
   s" : HID ( -- n ) 9 ;" XPK-LINE
   s" seal-package" XPK-LINE
   s" package B" XPK-LINE
   s" global" XPK-LINE
   s XPK-LINE
   s" ;package" XPK-LINE
   s" ;package" XPK-LINE
   SB$ ;

\ A public STRUCTURE in part B of sealed package Z: its constructor package is
\ the part B-SX of Z.
: XPK-SEALED-CTOR$ ( -- str )
   SB-RESET
   s" package Z" XPK-LINE
   s" private" XPK-LINE
   s" : HID ( -- n ) 9 ;" XPK-LINE
   s" seal-package" XPK-LINE
   s" package B" XPK-LINE
   s" public" XPK-LINE
   s" STRUCTURE sx FIELD v n ;STRUCTURE" XPK-LINE
   s" ;package" XPK-LINE
   s" ;package" XPK-LINE
   s" 1 . cr" XPK-LINE
   SB$ ;

\ A qualified STRUCTURE B:s in part B of a sealed package.
: XPK-SEALED-PART-STRUCT$ ( -- str )
   SB-RESET
   s" package P" XPK-LINE
   s" private" XPK-LINE
   s" : HID ( -- n ) 9 ;" XPK-LINE
   s" seal-package" XPK-LINE
   s" package B" XPK-LINE
   s" STRUCTURE B:s FIELD v n ;STRUCTURE" XPK-LINE
   s" ;package" XPK-LINE
   s" ;package" XPK-LINE
   SB$ ;

\ A MUTUAL in a sealed package.
: XPK-SEALED-MUTUAL$ ( -- str )
   SB-RESET
   s" package MU" XPK-LINE
   s" seal-package" XPK-LINE
   s" MUTUAL ma mb" XPK-LINE
   s" STRUCTURE ma FIELD v n ;STRUCTURE" XPK-LINE
   s" STRUCTURE mb FIELD w n ;STRUCTURE" XPK-LINE
   s" ;MUTUAL" XPK-LINE
   s" ;package" XPK-LINE
   SB$ ;

\ A public SUMTYPE in part B of sealed package Z: its constructor package is
\ the part B-SX of Z.
: XPK-SEALED-SUM-CTOR$ ( -- str )
   SB-RESET
   s" package Z" XPK-LINE
   s" private" XPK-LINE
   s" : HID ( -- n ) 9 ;" XPK-LINE
   s" seal-package" XPK-LINE
   s" package B" XPK-LINE
   s" public" XPK-LINE
   s" SUMTYPE sx VARIANT pa ;VARIANT ;SUMTYPE" XPK-LINE
   s" ;package" XPK-LINE
   s" ;package" XPK-LINE
   s" 1 . cr" XPK-LINE
   SB$ ;

\ A MUTUAL in a sealed package whose first member has a header.
: XPK-SEALED-MUTUAL-PARAM$ ( -- str )
   SB-RESET
   s" package MU" XPK-LINE
   s" seal-package" XPK-LINE
   s" MUTUAL pa<a> pb" XPK-LINE
   s" STRUCTURE pa<a> FIELD v a ;STRUCTURE" XPK-LINE
   s" STRUCTURE pb FIELD w n ;STRUCTURE" XPK-LINE
   s" ;MUTUAL" XPK-LINE
   s" ;package" XPK-LINE
   SB$ ;

\ A MUTUAL whose rejected first entry comes before a sealed package's name.
: XPK-SEALED-MUTUAL-ORDER$ ( -- str )
   SB-RESET
   s" package MS" XPK-LINE
   s" seal-package" XPK-LINE
   s" ;package" XPK-LINE
   s" MUTUAL Pa MS:pb" XPK-LINE
   s" STRUCTURE Pa FIELD v n ;STRUCTURE" XPK-LINE
   s" ;MUTUAL" XPK-LINE
   SB$ ;

\ A CALLBACK: in a sealed package.
: XPK-SEALED-CALLBACK$ ( -- str )
   SB-RESET
   s" require src/lib/ffi-callback.f" XPK-LINE
   s" package P" XPK-LINE
   s" private" XPK-LINE
   s" : HID ( -- n ) 9 ;" XPK-LINE
   s" seal-package" XPK-LINE
   s" CALLBACK: CB ( -- ) ;CALLBACK" XPK-LINE
   s" ;package" XPK-LINE
   SB$ ;

\ A CALLBACK: whose name is taken.
: XPK-TAKEN-CALLBACK$ ( -- str )
   SB-RESET
   s" require src/lib/ffi-callback.f" XPK-LINE
   s" : CB ( -- n ) 9 ;" XPK-LINE
   s" CALLBACK: CB ( -- ) ;CALLBACK" XPK-LINE
   SB$ ;

\ A CALLBACK: with no name.
: XPK-NAMELESS-CALLBACK$ ( -- str )
   SB-RESET
   s" require src/lib/ffi-callback.f" XPK-LINE
   s" CALLBACK: ( -- ) ;CALLBACK" XPK-LINE
   SB$ ;

\ A sealed package P, then the section word s, if any, and the line a.
: XPK-SEALED-LINE$ ( str str -- str ) {: s:str a:str :}
   SB-RESET
   s" package P" XPK-LINE
   s" private" XPK-LINE
   s" : HID ( -- n ) 9 ;" XPK-LINE
   s" seal-package" XPK-LINE
   s STR:LEN 0 > IF s XPK-LINE THEN
   a XPK-LINE
   s" ;package" XPK-LINE
   SB$ ;

\ Package XSB exports a private word of the sealed package XSA.
: XPK-SEALED-EXPORT$ ( -- str )
   SB-RESET
   s" package XSA" XPK-LINE
   s" private" XPK-LINE
   s" : HID ( -- n ) 9 ;" XPK-LINE
   s" seal-package" XPK-LINE
   s" ;package" XPK-LINE
   s" package XSB" XPK-LINE
   s" EXPORT XSA:HID" XPK-LINE
   s" ;package" XPK-LINE
   SB$ ;

\ A sealed package's part B defines in its private and public sections.
: XPK-PART-SECTIONS$ ( -- str )
   SB-RESET
   s" package P" XPK-LINE
   s" private" XPK-LINE
   s" : HID ( -- n ) 9 ;" XPK-LINE
   s" seal-package" XPK-LINE
   s" package B" XPK-LINE
   s" : PV ( -- n ) HID ;" XPK-LINE
   s" public" XPK-LINE
   s" : PB ( -- n ) PV 1+ ;" XPK-LINE
   s" ;package" XPK-LINE
   s" ;package" XPK-LINE
   SB$ ;

\ As XPK-PART-SECTIONS$, with part B using another package.
: XPK-PART-USING$ ( -- str )
   SB-RESET
   s" package U" XPK-LINE
   s" public" XPK-LINE
   s" : UW ( -- n ) 3 ;" XPK-LINE
   s" ;package" XPK-LINE
   s" package P" XPK-LINE
   s" private" XPK-LINE
   s" : HID ( -- n ) 9 ;" XPK-LINE
   s" seal-package" XPK-LINE
   s" package B" XPK-LINE
   s" using U" XPK-LINE
   s" : PV ( -- n ) UW HID + ;" XPK-LINE
   s" public" XPK-LINE
   s" : PB ( -- n ) PV ;" XPK-LINE
   s" ;using" XPK-LINE
   s" ;package" XPK-LINE
   s" ;package" XPK-LINE
   SB$ ;

\ A sealed package's part B defines B:PV from its global section.
: XPK-PART-QUALIFIED$ ( -- str )
   SB-RESET
   s" package P" XPK-LINE
   s" private" XPK-LINE
   s" : HID ( -- n ) 9 ;" XPK-LINE
   s" seal-package" XPK-LINE
   s" package B" XPK-LINE
   s" global" XPK-LINE
   s" : B:PV ( -- n ) HID ;" XPK-LINE
   s" ;package" XPK-LINE
   s" ;package" XPK-LINE
   SB$ ;

\ Types declared in XG's global section name its private xgcell; the OPAQUE
\ xgbox's generated words go to XG's private section, and the section after
\ it is global again.
: XPK-GLOBAL-TYPES$ ( -- str )
   SB-RESET
   s" package XG" XPK-LINE
   s" STRUCTURE xgcell FIELD v n ;STRUCTURE" XPK-LINE
   s" global" XPK-LINE
   s" SUMTYPE xgsum VARIANT at ^xgcell ;VARIANT VARIANT nil ;VARIANT ;SUMTYPE" XPK-LINE
   s" STRUCTURE xgbox OPAQUE FIELD c xgcell ;STRUCTURE" XPK-LINE
   s" ENUM xgopt VARIANT some FIELD c xgcell ;VARIANT VARIANT none ;VARIANT ;ENUM" XPK-LINE
   s" : XG-RUN ( n -- n ) XGCELL-MAKE XGBOX-MAKE XGBOX-UNMAKE XGCELL-UNMAKE 1 + ;" XPK-LINE
   s" ;package" XPK-LINE
   s" 40 XG-RUN . cr" XPK-LINE
   s" XG-XGSUM:nil drop 42 . cr" XPK-LINE
   s" XG-XGOPT:none drop 43 . cr" XPK-LINE
   SB$ ;

\ --- child spawn + outcome capture --------------------------------------------
\ Children run ENGINE-CANDIDATE:PATH$ over piped stdin or under --load.

: XPK-KEEP ( CMD:command -- CMD:command )
   CMD:OUT$ {: o:str :}
   o STR:LEN 1 max XPK-OUT-RESERVE
   o STR:DATA 0 XPK-OUT o STR:LEN BYTE-COPY  o STR:LEN XPK-OUT-U !
   CMD:ERR$ {: e:str :}
   e STR:LEN 1 max XPK-ERR-RESERVE
   e STR:DATA 0 XPK-ERR e STR:LEN BYTE-COPY  e STR:LEN XPK-ERR-U ! ;

\ Keeps the run's streams and its ending; src names a timed-out case.
: XPK-STORE! ( CMD:command PROCESS:ending str -- CMD:command )
   {: oc src:str :}
   XPK-KEEP
   oc MATCH PROCESS:ending
     exited OF XPK-RC ! 0 0= XPK-EXITED ! ENDOF
     signaled OF XPK-RC ! 0 0= 0= XPK-EXITED ! ENDOF
     timeout OF src XPK-OUT$ XPK-ERR$ T-TIMED-OUT ENDOF
   ;MATCH ;

\ Runs the candidate with the arguments args adds and stdin in.
: XPK-RUN ( [ CMD:command -- CMD:command ] str str -- )
   {: args in:str src:str :}
   [: args execute  in CMD:IN!
      ENGINE-CANDIDATE:PATH$ TIME:FOREVER CMD:RUN-OUTCOME
      src XPK-STORE! ;] CMD:WITH-COMMAND ;

: XPK-RUN-LOAD ( str -- )
   {: src:str :}
   XPK-CHILD src FS:WRITE-ALL
   [: s" --load" CMD:ARG+  XPK-CHILD CMD:ARG+ ;] s" " src XPK-RUN ;

: XPK-RUN-STDIN ( str -- ) {: src:str :}  [: ;] src src XPK-RUN ;

\ A tools/check.f run's arguments, up to its `--`.
: XPK-CHECK-ARGV ( CMD:command -- CMD:command )
   s" --load" CMD:ARG+
   s" tools/check.f" CMD:ARG+
   s" --" CMD:ARG+ ;

\ Runs the arguments args adds with empty stdin.
: XPK-SPAWN ( [ CMD:command -- CMD:command ] -- )
   s" " XPK-CHILD XPK-RUN ;

: XPK-RUN-CHECK ( -- )
   [: XPK-CHECK-ARGV  XPK-CHILD CMD:ARG+ ;] XPK-SPAWN ;

\ The verifier alone, without the run stage that would print the load's record.
: XPK-RUN-VERIFY ( -- )
   [: XPK-CHECK-ARGV  s" --verify-only" CMD:ARG+
      XPK-CHILD CMD:ARG+ ;] XPK-SPAWN ;

\ A program build of the child file a --load run wrote.
: XPK-RUN-BUILD ( -- )
   [: s" --load" CMD:ARG+  s" tools/hb-build.f" CMD:ARG+
      s" --" CMD:ARG+  XPK-CHILD CMD:ARG+
      s" -o" CMD:ARG+  XPK-PROG CMD:ARG+ ;] XPK-SPAWN ;

: XPK-ASSERT-RC ( n -- ) {: rc:n :}
   XPK-EXITED @ TTRUE
   XPK-RC @ rc T= ;

: XPK-OUT? ( str -- ) {: s:str :}  XPK-OUT$ s STR:CONTAINS? TTRUE ;

: XPK-ERR? ( str -- ) {: s:str :}  XPK-ERR$ s STR:CONTAINS? TTRUE ;

: XPK-PREPARE ( -- )
   FS:CLEANUP-RESET
   s" habu-export-pkg" FS:MKTEMP-DIR {: dir:str :}
   dir XPK-ROOT-BUF XPK-ROOT-U XPK-COPY!
   XPK-ROOT FS:CLEANUP-TREE+
   XPK-ROOT s" forge.f" XPK-CHILD-BUF FS:JOIN-PATH XPK-CHILD-U !
   XPK-ROOT s" forge-prog" XPK-PROG-BUF FS:JOIN-PATH XPK-PROG-U ! ;

: XPK-CLEANUP ( -- )
   FS:CLEANUP-RUN
   XPK-ROOT FS:EXISTS? TFALSE ;

\ --- cases ---------------------------------------------------------------------

\ The source s is rejected with record e and text c by stdin, by --load and
\ by the verifier alone.
: XPK-REJECT-ALL ( str str str -- ) {: s:str e:str c:str :}
   s XPK-RUN-STDIN 70 XPK-ASSERT-RC  e XPK-ERR?  c XPK-ERR?
   s XPK-RUN-LOAD 70 XPK-ASSERT-RC  e XPK-ERR?  c XPK-ERR?
   XPK-RUN-VERIFY 70 XPK-ASSERT-RC  e XPK-ERR?  c XPK-ERR? ;

\ The verifier alone leaves the export in the source s to the run with the
\ warning text c.
: XPK-DEFER-EXPORT ( str str -- ) {: s:str c:str :}
   XPK-CHILD s FS:WRITE-ALL
   XPK-RUN-VERIFY 0 XPK-ASSERT-RC  c XPK-ERR? ;

\ The last run was rejected for naming name, which it cannot find.
: XPK-UNFOUND ( str -- ) {: name:str :}
   70 XPK-ASSERT-RC  SB-RESET
   s" error[E-UNDEFINED]: cannot find word `" SB-APPEND
   name SB-APPEND  s" `" SB-APPEND
   SB$ XPK-ERR? ;

\ The source s is rejected for naming name by --load and by the verifier alone.
: XPK-UNDEFINED ( str str -- ) {: s:str name:str :}
   s XPK-RUN-LOAD name XPK-UNFOUND
   XPK-RUN-VERIFY name XPK-UNFOUND ;

\ A program cannot name the engine's dictionary reader name.
: XPK-READER ( str -- ) {: name:str :}
   name T-LABEL
   SB-RESET  s" ' " SB-APPEND  name SB-APPEND  s"  drop" XPK-LINE
   SB$ name XPK-UNDEFINED ;

: XPK-READERS ( -- )
   s" a program cannot run a private word by its wordlist" T-LABEL
   XPK-PRIVATE-WL-FORGE$ s" XREF-PRIVATE-WL" XPK-UNDEFINED
   XPK-PKG-PRIVATE-FORGE$ s" XREF-PKG-PRIVATE" XPK-UNDEFINED
   s" XREF-PUBLIC-ENTRY" XPK-READER
   s" SEAL-NDICT@" XPK-READER
   s" XREF-REC-ADDR" XPK-READER
   s" XREF-ADDR>INDEX" XPK-READER
   s" XREF-ADDR>REC" XPK-READER
   s" XREF-PTR@" XPK-READER
   s" XREF-EXT?" XPK-READER
   s" XREF-INLINE-NAME" XPK-READER
   s" XREF-NAME-A" XPK-READER ;

\ The line s is rejected by --load for naming data-base, which only the
\ engine's packages reach, by EXPORT.
: XPK-DBASE ( str -- ) {: s:str :}
   s XPK-DBASE-FORGE$ XPK-RUN-LOAD 70 XPK-ASSERT-RC
   s" error[E-UNDEFINED]" XPK-ERR?  s" `data-base`" XPK-ERR? ;

\ The last child rejected the word w with the error e.
: XPK-REJECTED ( str str -- ) {: w:str e:str :}
   70 XPK-ASSERT-RC  e XPK-ERR?
   SB-RESET  s" `" SB-APPEND  w SB-APPEND  s" `" SB-APPEND
   SB$ XPK-ERR? ;

\ --load and the verifier alone reject src for naming w, a cell word only the
\ engine's packages reach, with the error e at the source line l.
: XPK-CELL-WORD ( str str str str -- ) {: src:str w:str e:str l:str :}
   src XPK-RUN-LOAD  w e XPK-REJECTED  l XPK-ERR?
   XPK-RUN-VERIFY  w e XPK-REJECTED  l XPK-ERR? ;

\ The program s is rejected for naming w, which only the engine's packages
\ reach, and so is a user package's EXPORT of w.
: XPK-ENGINE-ONLY ( str str -- ) {: s:str w:str :}
   s XPK-RUN-LOAD  w s" error[E-UNDEFINED]" XPK-REJECTED
   XPK-RUN-VERIFY  w s" error[E-UNDEFINED]" XPK-REJECTED
   w XPK-SEALED-FORGE$ XPK-RUN-LOAD
   w s" error[E-SEALED-PACKAGE]" XPK-REJECTED ;

\ --load and the verifier alone reject src with record e: it names a private
\ word answering a main-region address, from which a program reaches any cell.
: XPK-BASE ( str str -- ) {: src:str e:str :}
   e T-LABEL
   src XPK-RUN-LOAD 70 XPK-ASSERT-RC  e XPK-ERR?
   XPK-RUN-VERIFY 70 XPK-ASSERT-RC  e XPK-ERR? ;

: XPK-BASES ( -- )
   S\" : P ( n -- ) BOOT:MAIN-REGION NCOMP-DISPATCH:DECL-CELL + cell-view ! ;\n64 P\n: Z ( -- n ) 1 ;\n"
   s" error[E-UNDEFINED]: cannot find word `BOOT:MAIN-REGION`" XPK-BASE
   S\" : XG ( -- ) ;\npackage XP\nwordlist BOOT:MAIN-REGION 40 + cell-view !\nEXPORT XG\n;package\n"
   s" error[E-UNDEFINED]: cannot find word `BOOT:MAIN-REGION`" XPK-BASE
   S\" : Q ( -- ) 12345 BOOT:EXIT-VECTOR ! ;\nQ\n"
   s" error[E-UNDEFINED]: cannot find word `BOOT:EXIT-VECTOR`" XPK-BASE
   S\" require src/lib/task.f\nTASK:MAIN-BASE $7F0 + @ TASK:MAIN-BASE $7F0 + !\n"
   s" error[E-UNDEFINED]: cannot find word `TASK:MAIN-BASE`" XPK-BASE
   S\" require src/lib/task.f\n: Z ( -- ) TASK:MAIN-BASE $30 + @ TASK:MAIN-BASE $30 + ! ;\nZ\n"
   s" error[E-UNDEFINED]: cannot find word `TASK:MAIN-BASE`" XPK-BASE
   S\" require src/arch/wasm/kernel-words.f\n: Z ( -- ) 1 WKWORDS:DATA-START ! ;\n"
   s" error[E-UNDEFINED]: cannot find word `WKWORDS:DATA-START`" XPK-BASE
   s" BOOT:MAIN-REGION" XPK-SEALED-FORGE$
   s" error[E-SEALED-PACKAGE]: `BOOT:MAIN-REGION` is private to `BOOT`" XPK-BASE
   s" TASK:MAIN-BASE" XPK-SEALED-FORGE$
   s" error[E-SEALED-PACKAGE]: `TASK:MAIN-BASE` is private to `TASK`" XPK-BASE ;

\ Each word below answers the address of a REJECTION cell or buffer, which a
\ program never reaches; JSON's cell lies in the main region.
: XPK-FLAG-CELLS ( -- )
   S\" : Z ( -- ) REJECTION:JSON BYTE-VIEW REJECTION-JSON-CELL - CELL-VIEW drop ;\nZ\n"
   s" error[E-UNDEFINED]: cannot find word `REJECTION:JSON`" XPK-BASE
   S\" : Z ( -- ) REJECTION:QUIET drop ;\nZ\n"
   s" error[E-UNDEFINED]: cannot find word `REJECTION:QUIET`" XPK-BASE
   S\" : Z ( -- ) REJECTION:DEST drop ;\nZ\n"
   s" error[E-UNDEFINED]: cannot find word `REJECTION:DEST`" XPK-BASE
   S\" : Z ( -- ) REJECTION:TEXT-LEN drop ;\nZ\n"
   s" error[E-UNDEFINED]: cannot find word `REJECTION:TEXT-LEN`" XPK-BASE
   S\" : Z ( -- ) REJECTION:TEXT drop ;\nZ\n"
   s" error[E-UNDEFINED]: cannot find word `REJECTION:TEXT`" XPK-BASE
   S\" : Z ( -- ) REJECTION:SOURCE-BYTE drop ;\nZ\n"
   s" error[E-UNDEFINED]: cannot find word `REJECTION:SOURCE-BYTE`" XPK-BASE ;

: XPK-POSITIVES ( -- )
   s" dual-name execution + checked callers" T-LABEL
   XPK-OK-FORGE$ XPK-RUN-STDIN 0 XPK-ASSERT-RC s" 14" XPK-OUT? s" 10" XPK-OUT?
   s" generated ctor re-export allowed; checked alias caller compiles" T-LABEL
   XPK-CTOR-FORGE$ XPK-RUN-STDIN 0 XPK-ASSERT-RC s" ctor-alias-ok" XPK-OUT?
   s" a program reads STR's exports of its primitives" T-LABEL
   XPK-STR-PRIM-FORGE$ XPK-RUN-STDIN 0 XPK-ASSERT-RC
   XPK-OUT$ S\" 97\n3\n" T$=
   s" data record exports (--load)" T-LABEL
   XPK-DATA-FORGE$ XPK-RUN-LOAD 0 XPK-ASSERT-RC s" 42" XPK-OUT?
   s" an unsealed package's private word exports (--load)" T-LABEL
   XPK-PRIV-FORGE$ XPK-RUN-LOAD 0 XPK-ASSERT-RC s" 73" XPK-OUT? ;

: XPK-NEGATIVES ( -- )
   s" undefined source rejects (stdin)" T-LABEL
   XPK-UNDEF-FORGE$ XPK-RUN-STDIN 70 XPK-ASSERT-RC
   s" NOSUCH-EXPORT-SRC" XPK-ERR?
   s" undefined source rejects (--load)" T-LABEL
   XPK-UNDEF-FORGE$ XPK-RUN-LOAD 70 XPK-ASSERT-RC
   s" missing name rejects" T-LABEL
   XPK-NONAME-FORGE$ XPK-RUN-STDIN 70 XPK-ASSERT-RC
   s" duplicate tail rejects with labeled diagnosis" T-LABEL
   XPK-DUP-FORGE$ XPK-RUN-STDIN 70 XPK-ASSERT-RC
   s" error[E-DUPLICATE-DEFINITION]" XPK-ERR?
   s" self-export rejects as duplicate" T-LABEL
   XPK-SELF-FORGE$ XPK-RUN-STDIN 70 XPK-ASSERT-RC
   s" primitive source rejects (E-EXPORT-PRIM)" T-LABEL
   XPK-PRIM-FORGE$ XPK-RUN-STDIN 70 XPK-ASSERT-RC
   s" error[E-EXPORT-PRIM]" XPK-ERR?  s" `dup`" XPK-ERR?
   s" a definition cannot name data-base bare (E-UNDEFINED)" T-LABEL
   s" : F ( -- ^n ) data-base ;" XPK-DBASE
   s" top level cannot name data-base bare (E-UNDEFINED)" T-LABEL
   s" data-base drop" XPK-DBASE
   s" ' cannot take data-base bare (E-UNDEFINED)" T-LABEL
   s" ' data-base drop" XPK-DBASE
   s" an evaluated text cannot name data-base bare (E-UNDEFINED)" T-LABEL
   S\" s\" data-base drop\" evaluate" XPK-DBASE
   s" a user package cannot export BOOT's data-base (E-SEALED-PACKAGE, --load)" T-LABEL
   s" BOOT:data-base" XPK-SEALED-FORGE$ XPK-RUN-LOAD 70 XPK-ASSERT-RC
   s" error[E-SEALED-PACKAGE]: `BOOT:data-base` is private to `BOOT`" XPK-ERR?
   s" a program build cannot export BOOT's data-base (E-SEALED-PACKAGE)" T-LABEL
   XPK-RUN-BUILD 70 XPK-ASSERT-RC
   s" error[E-SEALED-PACKAGE]: `BOOT:data-base` is private to `BOOT`" XPK-ERR?
   s" a program cannot store a quotation with xt! (E-UNDEFINED)" T-LABEL
   S\" : T ( -- n ) 1 ;\nvariable V\n' T V xt!\n" s" xt!"
   s" error[E-UNDEFINED]" s" 3 | ' T V xt!" XPK-CELL-WORD
   s" a program cannot mark a pointer cell (E-UNDEFINED)" T-LABEL
   S\" variable V\nV ptr-cell-mark\n" s" ptr-cell-mark"
   s" error[E-UNDEFINED]" s" 2 | V ptr-cell-mark" XPK-CELL-WORD
   s" a program cannot mark a scratch cell (E-UNDEFINED)" T-LABEL
   S\" variable V\nV scratch-cell-mark\n" s" scratch-cell-mark"
   s" error[E-UNDEFINED]" s" 2 | V scratch-cell-mark" XPK-CELL-WORD
   s" a program cannot store a pointer with ptr-cell! (E-UNDEFINED)" T-LABEL
   S\" variable V\nTYPED-VARIABLE C ^n\nV C ptr-cell!\n" s" ptr-cell!"
   s" error[E-UNDEFINED]" s" 3 | V C ptr-cell!" XPK-CELL-WORD
   s" a user package cannot export BOOT's xt! (E-SEALED-PACKAGE)" T-LABEL
   s" BOOT:xt!" XPK-SEALED-FORGE$ s" BOOT:xt!"
   s" error[E-SEALED-PACKAGE]" s" 3 | EXPORT BOOT:xt!" XPK-CELL-WORD
   s" a program cannot reach the checker's declaration table" T-LABEL
   XPK-DECLARATIONS-FORGE$ s" CHECKER-REG:DECLARATIONS" XPK-ENGINE-ONLY
   s" a program cannot reach a built body's effect cell" T-LABEL
   XPK-EFFECT-CELL-FORGE$ s" BODY-ITEMS:EFFECT-CELL" XPK-ENGINE-ONLY
   s" a word the checker judges rejects (E-EXPORT-PRIM)" T-LABEL
   XPK-JUDGED-FORGE$ s" error[E-EXPORT-PRIM]" s" is built into the checker"
   XPK-REJECT-ALL
   s" a top-level keyword rejects (E-EXPORT-UNDEFINED)" T-LABEL
   XPK-KEYWORD-FORGE$ s" error[E-EXPORT-UNDEFINED]" s" is a top-level keyword"
   XPK-REJECT-ALL
   s" a top-level parser rejects (E-EXPORT-UNDEFINED)" T-LABEL
   XPK-PARSER-FORGE$ s" error[E-EXPORT-UNDEFINED]"
   s" `char` is a top-level parser, not a word, so no package can export it"
   XPK-REJECT-ALL
   s" a used package's public rejects bare (E-EXPORT-UNDEFINED)" T-LABEL
   s" XW" XPK-USED-FORGE$ s" error[E-EXPORT-UNDEFINED]"
   s" is a public of used package `U`" XPK-REJECT-ALL
   s" a used package's public HOST rejects bare (E-EXPORT-UNDEFINED)" T-LABEL
   s" HOST" XPK-USED-FORGE$ s" error[E-EXPORT-UNDEFINED]"
   s" is a public of used package `U`" XPK-REJECT-ALL
   s" a used part's public rejects bare, named by its tail" T-LABEL
   XPK-PART-FORGE$ s" error[E-EXPORT-UNDEFINED]"
   s" is a public of used package `XPA:U`" XPK-REJECT-ALL
   s" a word whose type only evaluate makes exports at the run" T-LABEL
   XPK-UNSEEN-FORGE$ s" the check leaves `XUP:F` to the run" XPK-DEFER-EXPORT
   s" a called part's word whose type only evaluate makes exports at the run" T-LABEL
   XPK-UNSEEN-PART-FORGE$ s" the check leaves `XUP:F` to the run" XPK-DEFER-EXPORT
   s" an unsealed package's private word of that type exports at the run" T-LABEL
   XPK-UNSEEN-PRIVATE-FORGE$ s" the check leaves `XUV:F` to the run" XPK-DEFER-EXPORT
   s" a keyword tail after evaluate still rejects" T-LABEL
   XPK-UNSEEN-KEYWORD-FORGE$ s" error[E-EXPORT-UNDEFINED]"
   s" `if` is a keyword of a definition's body" XPK-REJECT-ALL
   s" an evaluated `host` exports" T-LABEL
   XPK-UNSEEN-HOST-FORGE$ {: host:str :}
   host s" the check leaves `host` to the run" XPK-DEFER-EXPORT
   host XPK-RUN-LOAD 0 XPK-ASSERT-RC  s" 1" XPK-OUT?
   s" a sealed package's private word of that type rejects" T-LABEL
   XPK-UNSEEN-SEALED-FORGE$ s" error[E-SEALED-PACKAGE]"
   s" `XUX:F` is private to `XUX`" XPK-REJECT-ALL
   s" a used package a part hides rejects bare, with the part to rename" T-LABEL
   XPK-HIDDEN-FORGE$ s" error[E-EXPORT-UNDEFINED]"
   s" = help: rename the part `XPH:U`, which hides package `U` here" XPK-REJECT-ALL
   s" an undefined source after a private STRUCTURE rejects" T-LABEL
   XPK-STRUCT-FORGE$ s" error[E-EXPORT-UNDEFINED]"
   s" cannot find word `QX:BOX-MAKE` to export" XPK-REJECT-ALL
   s" a primitive spelled as a keyword rejects (E-EXPORT-PRIM)" T-LABEL
   XPK-CREATE-FORGE$ s" error[E-EXPORT-PRIM]" s" `create` is a primitive"
   XPK-REJECT-ALL
   s" exporting a primitive private to other packages is not found (E-EXPORT-UNDEFINED)" T-LABEL
   XPK-PRIVATE-PRIM-FORGE$ XPK-RUN-STDIN 70 XPK-ASSERT-RC
   s" error[E-EXPORT-UNDEFINED]" XPK-ERR?  s" `patch32`" XPK-ERR?
   s" exporting a declaration names it (E-EXPORT-UNSAFE)" T-LABEL
   XPK-DECL-EXPORT-FORGE$ XPK-RUN-STDIN 70 XPK-ASSERT-RC
   s" error[E-EXPORT-UNSAFE]" XPK-ERR?  s" `ENUM` is a declaration" XPK-ERR?
   s" top-level EXPORT rejects (E-EXPORT-NO-PACKAGE)" T-LABEL
   XPK-TOP-FORGE$ XPK-RUN-STDIN 70 XPK-ASSERT-RC
   s" error[E-EXPORT-NO-PACKAGE]" XPK-ERR? ;

\ A name a global section's package does not publish is E-UNDEFINED.
: XPK-GLOBAL-UNDEFINED ( str -- ) {: s:str :}
   s T-LABEL
   s XPK-GLOBAL-AFTER$ XPK-RUN-LOAD 70 XPK-ASSERT-RC
   s" E-UNDEFINED" XPK-ERR? ;

\ Both --load and tools/check.f reject the source s with the record e
\ and, unless it is empty, the caret line c.
: XPK-SEALED ( str str str -- ) {: s:str e:str c:str :}
   s XPK-RUN-LOAD
   e XPK-ERR?  c STR:LEN 0 > IF c XPK-ERR? THEN  70 XPK-ASSERT-RC
   XPK-RUN-CHECK
   e XPK-ERR?  c STR:LEN 0 > IF c XPK-ERR? THEN  70 XPK-ASSERT-RC ;

\ Both --load and tools/check.f accept the source.
: XPK-ACCEPT-BOTH ( str -- )
   XPK-RUN-LOAD 0 XPK-ASSERT-RC
   XPK-RUN-CHECK 0 XPK-ASSERT-RC ;

: XPK-GLOBAL ( -- )
   s" a global section's word is bare and calls the package's private word" T-LABEL
   XPK-GLOBAL-FORGE$ XPK-RUN-LOAD 0 XPK-ASSERT-RC s" 42" XPK-OUT?
   s" tools/check.f accepts the global section" T-LABEL
   XPK-RUN-CHECK 0 XPK-ASSERT-RC
   s" PKG:P-GLOBAL" XPK-GLOBAL-UNDEFINED
   s" P-HELP" XPK-GLOBAL-UNDEFINED
   s" PKG:P-HELP" XPK-GLOBAL-UNDEFINED
   s" types declared in a global section" T-LABEL
   XPK-GLOBAL-TYPES$ XPK-RUN-LOAD 0 XPK-ASSERT-RC
   s" 41" XPK-OUT?  s" 42" XPK-OUT?  s" 43" XPK-OUT?
   s" tools/check.f accepts types declared in a global section" T-LABEL
   XPK-RUN-CHECK 0 XPK-ASSERT-RC
   s" global outside a package is rejected" T-LABEL
   XPK-GLOBAL-OUTSIDE$ XPK-RUN-LOAD 70 XPK-ASSERT-RC
   s" E-PKG-CONTEXT" XPK-ERR?
   s" `;package` outside a package is rejected by every reader" T-LABEL
   XPK-END-PACKAGE-OUTSIDE$ XPK-RUN-LOAD 70 XPK-ASSERT-RC
   s" E-PKG-CONTEXT" XPK-ERR?
   XPK-RUN-CHECK 70 XPK-ASSERT-RC  s" E-PKG-CONTEXT" XPK-ERR?
   XPK-RUN-VERIFY 70 XPK-ASSERT-RC  s" E-PKG-CONTEXT" XPK-ERR?
   s" `;package` of a package rendered text opened is accepted" T-LABEL
   XPK-EVAL-OPEN$ XPK-ACCEPT-BOTH
   s" `public` in a package rendered text opened is accepted" T-LABEL
   XPK-EVAL-PUBLIC$ XPK-ACCEPT-BOTH
   s" a sealed package's global section takes no definition" T-LABEL
   XPK-GLOBAL-SEALED$ XPK-RUN-LOAD 70 XPK-ASSERT-RC
   s" E-SEALED-PACKAGE" XPK-ERR?
   s" tools/check.f rejects a sealed package's global definition" T-LABEL
   XPK-RUN-CHECK 70 XPK-ASSERT-RC
   s" E-SEALED-PACKAGE" XPK-ERR?
   s" a sealed package takes no qualified definition" T-LABEL
   XPK-SEALED-QUALIFIED$ s" E-SEALED-PACKAGE" s" " XPK-SEALED
   s" a sealed package's private word takes no EXPORT" T-LABEL
   XPK-SEALED-EXPORT$
   s" error[E-SEALED-PACKAGE]: `XSA:HID` is private to `XSA`, which is sealed"
   s" |        ^^^^^^^ private to a sealed package" XPK-SEALED
   s" the verifier alone rejects it" T-LABEL
   XPK-RUN-VERIFY
   s" error[E-SEALED-PACKAGE]: `XSA:HID` is private to `XSA`, which is sealed" XPK-ERR?
   70 XPK-ASSERT-RC
   s" a sealed package's EXPORT is judged at its seal before its source" T-LABEL
   s" " s" EXPORT NOPE:X" XPK-SEALED-LINE$
   s" error[E-SEALED-PACKAGE]: `NOPE:X` would change a sealed package"
   s" |        ^^^^^^ sealed" XPK-SEALED
   s" a sealed package's part takes no global definition" T-LABEL
   s" : LATE ( -- n ) HID ;" XPK-SEALED-PART$ s" E-SEALED-PACKAGE" s" " XPK-SEALED
   s" a sealed package's part takes no global EXPORT" T-LABEL
   s" EXPORT U:UW" XPK-SEALED-PART$ s" E-SEALED-PACKAGE" s" " XPK-SEALED
   s" a sealed package's global section takes no STRUCTURE" T-LABEL
   XPK-SEALED-STRUCTURE$
   s" error[E-SEALED-PACKAGE]: `gbox` would change a sealed package" s" " XPK-SEALED
   s" a sealed package takes no DEFTYPE" T-LABEL
   XPK-SEALED-DEFTYPE$
   s" error[E-SEALED-PACKAGE]: `GDT` would change a sealed package" s" " XPK-SEALED
   s" a sealed package takes no DEFTYPE without a base" T-LABEL
   XPK-SEALED-DEFTYPE-BARE$
   s" error[E-SEALED-PACKAGE]: `GDU` would change a sealed package" s" " XPK-SEALED
   s" a sealed package takes no STRUCTURE whose header does not parse, named as written" T-LABEL
   XPK-SEALED-PARAM$
   s" error[E-SEALED-PACKAGE]: `gbx` would change a sealed package"
   s" |           ^^^ sealed" XPK-SEALED
   s" a sealed package takes no ENUM" T-LABEL
   s" global" s" ENUM ge ge-a ge-b ;ENUM" XPK-SEALED-LINE$
   s" error[E-SEALED-PACKAGE]: `ge` would change a sealed package" s" " XPK-SEALED
   s" a sealed package takes no SUMTYPE" T-LABEL
   s" " s" SUMTYPE gsum VARIANT ga ;VARIANT VARIANT gb ;VARIANT ;SUMTYPE" XPK-SEALED-LINE$
   s" error[E-SEALED-PACKAGE]: `gsum` would change a sealed package" s" " XPK-SEALED
   s" a sealed package takes no parametric NEWTYPE" T-LABEL
   s" " s" NEWTYPE gp<a> a" XPK-SEALED-LINE$
   s" error[E-SEALED-PACKAGE]: `gp` would change a sealed package" s" " XPK-SEALED
   s" a sealed package takes no qualified STRUCTURE" T-LABEL
   s" " s" STRUCTURE q:s FIELD v n ;STRUCTURE" XPK-SEALED-LINE$
   s" error[E-SEALED-PACKAGE]: `q:s` would change a sealed package" s" " XPK-SEALED
   s" a sealed package takes no DYNAMIC-BUFFER, named at its name" T-LABEL
   s" " s" DYNAMIC-BUFFER DBX u8" XPK-SEALED-LINE$
   s" error[E-SEALED-PACKAGE]: `DBX` would change a sealed package"
   s" |                ^^^ sealed" XPK-SEALED
   s" a sealed package takes no HEAP, named as written" T-LABEL
   s" " s" HEAP HX n" XPK-SEALED-LINE$
   s" error[E-SEALED-PACKAGE]: `HX` would change a sealed package"
   s" |      ^^ sealed" XPK-SEALED
   s" a sealed package takes no ARENA, named as written" T-LABEL
   s" " s" ARENA AX n" XPK-SEALED-LINE$
   s" error[E-SEALED-PACKAGE]: `AX` would change a sealed package"
   s" |       ^^ sealed" XPK-SEALED
   s" a sealed package takes no HEAP, rejected before its type" T-LABEL
   s" " s" HEAP HX nosuch" XPK-SEALED-LINE$
   s" error[E-SEALED-PACKAGE]: `HX` would change a sealed package"
   s" |      ^^ sealed" XPK-SEALED
   s" a sealed package takes no TYPED-VARIABLE, rejected before its type" T-LABEL
   s" " s" TYPED-VARIABLE TV nosuch" XPK-SEALED-LINE$
   s" error[E-SEALED-PACKAGE]: `TV` would change a sealed package"
   s" |                ^^ sealed" XPK-SEALED
   s" a storage name that ends in `:` rejects under both loaders" T-LABEL
   SB-RESET s" HEAP P: n" XPK-LINE SB$
   s" error[E-BAD-STORAGE]: the name `P:` ends in `:`" s" " XPK-SEALED
   s" a name whose final `:` dropped still ends in one gets a rename" T-LABEL
   SB-RESET s" TYPED-VARIABLE a:: n" XPK-LINE SB$
   s" error[E-BAD-STORAGE]: the name `a::` ends in `:`"
   s" rename `a::` with at most one inner `:` and none at its end" XPK-SEALED
   s" a sealed package takes no CWORK-VARIABLE, rejected before its type" T-LABEL
   SB-RESET s" require src/compiler/workspace.f" XPK-LINE
   s" package P" XPK-LINE
   s" seal-package" XPK-LINE
   s" 0 CWORK-VARIABLE CV nosuch" XPK-LINE SB$
   s" error[E-SEALED-PACKAGE]: `CV` would change a sealed package"
   s" |                  ^^ sealed" XPK-SEALED
   s" a DEFER-LAYOUT-BUFFER's taken NAME-BIND rejects before its type" T-LABEL
   SB-RESET s" : DL-BIND ( -- n ) 1 ;" XPK-LINE
   s" DEFER-LAYOUT-BUFFER DL nosuch" XPK-LINE SB$
   s" error[E-DUPLICATE-DEFINITION]: `DL-BIND` is already defined in this wordlist"
   s" |                     ^^ already defined" XPK-SEALED
   s" a sealed package takes no DEFTYPE over a base, named in full" T-LABEL
   s" " s" DEFTYPE GD<a> n" XPK-SEALED-LINE$
   s" error[E-SEALED-PACKAGE]: `GD<a>` would change a sealed package"
   s" |         ^^^^^ sealed" XPK-SEALED
   s" a sealed package takes no parametric DEFTYPE header, named at the family" T-LABEL
   s" " s" DEFTYPE GD<a>" XPK-SEALED-LINE$
   s" error[E-SEALED-PACKAGE]: `GD` would change a sealed package"
   s" |         ^^ sealed" XPK-SEALED
   s" a sealed package takes no ARENA, rejected before its taken words" T-LABEL
   SB-RESET s" package P" XPK-LINE  s" private" XPK-LINE
   s" : AX-NEW ( -- n ) 1 ;" XPK-LINE  s" seal-package" XPK-LINE
   s" ARENA AX n" XPK-LINE  s" ;package" XPK-LINE SB$
   s" error[E-SEALED-PACKAGE]: `AX` would change a sealed package"
   s" |       ^^ sealed" XPK-SEALED
   s" a sealed constructor package takes no STRUCTURE's MAKE, named at the family" T-LABEL
   XPK-SEALED-CTOR$
   s" error[E-SEALED-PACKAGE]: `B-SX:MAKE` would change a sealed package"
   s" |           ^^ sealed" XPK-SEALED
   s" a sealed package's part rejects a qualified STRUCTURE as an unsealed one does" T-LABEL
   XPK-SEALED-PART-STRUCT$ s" bad structure declaration `B:s`" s" " XPK-SEALED
   s" a sealed package takes no MUTUAL" T-LABEL
   XPK-SEALED-MUTUAL$
   s" error[E-SEALED-PACKAGE]: `ma` would change a sealed package" s" " XPK-SEALED
   s" a sealed constructor package takes no SUMTYPE's variant, named at the family" T-LABEL
   XPK-SEALED-SUM-CTOR$
   s" error[E-SEALED-PACKAGE]: `B-SX:PA` would change a sealed package"
   s" |         ^^ sealed" XPK-SEALED
   s" a sealed package takes no MUTUAL member with a header, named at its family" T-LABEL
   XPK-SEALED-MUTUAL-PARAM$
   s" error[E-SEALED-PACKAGE]: `pa` would change a sealed package"
   s" |        ^^ sealed" XPK-SEALED
   s" a MUTUAL's entries are judged in order, a bad name before a sealed one" T-LABEL
   XPK-SEALED-MUTUAL-ORDER$
   s" error[E-BAD-DECLARATION]: bad mutual declaration `Pa`"
   s" |        ^^ name must be a lowercase family tail" XPK-SEALED
   s" a sealed package takes no CALLBACK:, named at its name" T-LABEL
   XPK-SEALED-CALLBACK$
   s" error[E-SEALED-PACKAGE]: `CB` would change a sealed package"
   s" |           ^^ sealed" XPK-SEALED
   s" a CALLBACK: whose name is taken, named at its name" T-LABEL
   XPK-TAKEN-CALLBACK$
   s" error[E-DUPLICATE-DEFINITION]: `CB` is already defined in this wordlist"
   s" |           ^^ already defined" XPK-SEALED
   s" a CALLBACK: with no name, named at its '('" T-LABEL
   XPK-NAMELESS-CALLBACK$
   s" error[E-FFI-SYNTAX]: expected a callback name, found '('"
   s" |           ^ the definer was reading here" XPK-SEALED
   s" a CALLBACK: whose derived word is taken, named at its name" T-LABEL
   SB-RESET s" require src/lib/ffi-callback.f" XPK-LINE
   s" : CB-BODY ( -- n ) 9 ;" XPK-LINE  s" CALLBACK: CB ( -- ) ;CALLBACK" XPK-LINE SB$
   s" error[E-DUPLICATE-DEFINITION]: `CB-BODY` is already defined in this wordlist"
   s" |           ^^ already defined" XPK-SEALED
   s" a group word defined inside CALLBACK:, named at ;CALLBACK" T-LABEL
   SB-RESET s" require src/lib/ffi-callback.f" XPK-LINE
   s" CALLBACK: CB ( -- )" XPK-LINE  s" : CB-ENTRY ( -- n ) 9 ;" XPK-LINE
   s" ;CALLBACK" XPK-LINE SB$
   s" error[E-DUPLICATE-DEFINITION]: `CB-ENTRY` is already defined in this wordlist"
   s" | ^^^^^^^^^ already defined" XPK-SEALED
   XPK-RUN-VERIFY  s" | ^^^^^^^^^ already defined" XPK-ERR?  70 XPK-ASSERT-RC
   s" an engine word nothing used yet takes no redefinition" T-LABEL
   SB-RESET s" : DEFTYPE ( -- n ) 7 ;" XPK-LINE  s" DEFTYPE . cr" XPK-LINE SB$
   s" error[E-DUPLICATE-DEFINITION]: `DEFTYPE` is already defined in this wordlist"
   s" |   ^^^^^^^ already defined" XPK-SEALED
   s" an export whose tail the package already defines, named at its tail" T-LABEL
   SB-RESET
   s" package U" XPK-LINE  s" public" XPK-LINE  s" : XW ( -- n ) 7 ;" XPK-LINE
   s" ;package" XPK-LINE
   s" package Q" XPK-LINE  s" public" XPK-LINE  s" : XW ( -- n ) 1 ;" XPK-LINE
   s" EXPORT U:XW" XPK-LINE  s" ;package" XPK-LINE  s" 1 . cr" XPK-LINE SB$
   s" error[E-DUPLICATE-DEFINITION]: `XW` is already defined in this wordlist"
   s" |          ^^ already defined" XPK-SEALED
   s" an export whose clause the package already defines, named at its tail" T-LABEL
   SB-RESET
   s" package U" XPK-LINE  s" public" XPK-LINE
   s" : MK ( n -- ) create , does> ( -- n ) @ ;" XPK-LINE  s" ;package" XPK-LINE
   s" package Q" XPK-LINE  s" public" XPK-LINE  s" : MK;does ( -- n ) 1 ;" XPK-LINE
   s" EXPORT U:MK" XPK-LINE  s" ;package" XPK-LINE  s" 1 . cr" XPK-LINE SB$
   s" error[E-DUPLICATE-DEFINITION]: `MK;does` is already defined in this wordlist"
   s" |          ^^ its clause's name is taken" XPK-SEALED
   XPK-RUN-VERIFY  s" |          ^^ its clause's name is taken" XPK-ERR?  70 XPK-ASSERT-RC
   s" a sealed package's part defines in its private and public sections" T-LABEL
   XPK-PART-SECTIONS$ XPK-ACCEPT-BOTH
   s" a sealed package's part defines under a using" T-LABEL
   XPK-PART-USING$ XPK-ACCEPT-BOTH
   s" a sealed package's part defines B:X into itself" T-LABEL
   XPK-PART-QUALIFIED$ XPK-ACCEPT-BOTH
   s" a word spelled as a top-level keyword exports" T-LABEL
   SB-RESET
   s" package XP" XPK-LINE  s" : HOST ( -- n ) 7 ;" XPK-LINE
   s" public" XPK-LINE  s" EXPORT HOST" XPK-LINE  s" ;package" XPK-LINE
   s" XP:HOST . cr" XPK-LINE  SB$ XPK-ACCEPT-BOTH ;

\ The declaration words are their packages' global words over private
\ implementations: a checked body reaches no implementation, and may not call
\ the declaration word itself.
: XPK-DECL-REJECT ( str str -- ) {: s:str e:str :}
   s T-LABEL
   SB-RESET s XPK-LINE SB$ XPK-RUN-LOAD 70 XPK-ASSERT-RC
   e XPK-ERR? ;

: XPK-DECL ( -- )
   s" : XPK-DECL-ENUM ( -- ) ENUM-DECL:DECLARE-ENUM ;" s" E-UNDEFINED" XPK-DECL-REJECT
   s" : XPK-DECL-SD ( -- ) STRUCTURE-DECL:DECLARE-STRUCTURE ;" s" E-UNDEFINED" XPK-DECL-REJECT
   s" : XPK-DECL-TV ( -- ) LBUF:TYPED-VARIABLE ;" s" E-UNDEFINED" XPK-DECL-REJECT
   s" : XPK-DECL-DS ( -- ) DYNAMIC-STORAGE:DECLARE ;" s" E-UNDEFINED" XPK-DECL-REJECT
   s" : XPK-DECL-AR ( -- ) ARENA-DECL:RUN ;" s" E-UNDEFINED" XPK-DECL-REJECT
   s" : XPK-DECL-SUM ( -- ) TYPE-DECL:TDECL-SUMTYPE ;" s" E-UNDEFINED" XPK-DECL-REJECT
   s" : XPK-DECL-NT ( -- ) STRUCTURE-DECL:SD-WRAP ;" s" E-UNDEFINED" XPK-DECL-REJECT
   s" : XPK-DECL-ENUM ( -- ) ENUM ;" s" E-UNSAFE" XPK-DECL-REJECT
   s" : XPK-DECL-SUMT ( -- ) SUMTYPE ;" s" E-UNSAFE" XPK-DECL-REJECT
   s" : XPK-DECL-USER ( -- ) TASK:+USER ;" T-LABEL
   SB-RESET  s" require src/lib/task.f" XPK-LINE
   s" : XPK-DECL-USER ( -- ) TASK:+USER ;" XPK-LINE
   SB$ XPK-RUN-LOAD 70 XPK-ASSERT-RC
   s" E-UNSAFE" XPK-ERR?
   s" : XPK-DECL-RX ( -- ) XU:+USER ;" T-LABEL
   SB-RESET  s" require src/lib/task.f" XPK-LINE
   s" package XU public" XPK-LINE  s" export TASK:+USER" XPK-LINE
   s" ;package" XPK-LINE  s" : XPK-DECL-RX ( -- ) XU:+USER ;" XPK-LINE
   SB$
   s" error[E-UNSAFE]: `XU:+USER` reads source or changes the compiler's or checker's state, which no stack effect describes"
   s" |                      ^^^^^^^^ not allowed in a checked body" XPK-SEALED ;

\ The source ctor and its alias must behave alike at top level: both run and
\ leave their two-cell value, and a primitive over it (dup) is rejected alike
\ (E-LAYOUT-VALUE, same rc), proving the alias carries the constructor's effect; equality is
\ the contract.
variable XPK-WIDE-EXITED   variable XPK-WIDE-RC

: XPK-WIDE-PARITY ( -- )
   s" interpret wide gate: source ctor" T-LABEL
   XPK-CTOR-WIDE-SRC-FORGE$ XPK-RUN-STDIN
   s" ran-wide" XPK-OUT?
   s" error[E-LAYOUT-VALUE]" XPK-ERR?  s" `dup`" XPK-ERR?
   XPK-EXITED @ XPK-WIDE-EXITED !  XPK-RC @ XPK-WIDE-RC !
   XPK-RC @ 0 T<>
   s" interpret wide gate: alias behaves identically" T-LABEL
   XPK-CTOR-WIDE-ALIAS-FORGE$ XPK-RUN-STDIN
   s" ran-wide" XPK-OUT?
   s" error[E-LAYOUT-VALUE]" XPK-ERR?  s" `dup`" XPK-ERR?
   XPK-EXITED @ TTRUE  XPK-WIDE-EXITED @ TTRUE
   XPK-RC @ XPK-WIDE-RC @ T= ;

: XPK-PT-LINES ( -- )
   s" package PT" XPK-LINE
   s" public" XPK-LINE
   s" STRUCTURE point FIELD x n FIELD y n ;STRUCTURE" XPK-LINE
   s" : AT ( n n -- point ) PT-POINT:MAKE ;" XPK-LINE
   s" : SMASH ( point -- point ) 1 throw ;" XPK-LINE
   s" ;package" XPK-LINE
   s" 2 3 PT:AT" XPK-LINE ;

\ A point, then the primitive s on its own line, run; the record names s.
: XPK-PT-XPORT ( str -- ) {: s:str :}
   s T-LABEL
   SB-RESET XPK-PT-LINES  s XPK-LINE  SB$ XPK-RUN-STDIN
   70 XPK-ASSERT-RC  s" error[E-LAYOUT-VALUE]: `" XPK-ERR?
   SB-RESET s" `" SB-APPEND  s SB-APPEND
   s" ` at top level would take part of a value held in more than one cell" SB-APPEND
   SB$ XPK-ERR? ;

\ `constant` over a point is rejected at the keyword, before it takes a cell.
: XPK-PT-CONSTANT ( -- )
   s" top-level constant over a point" T-LABEL
   SB-RESET XPK-PT-LINES  s" constant K" XPK-LINE  SB$ XPK-RUN-STDIN
   70 XPK-ASSERT-RC
   s" error[E-LAYOUT-VALUE]: `constant` would take one cell of `pt:point`, a value held in more than one cell"
   XPK-ERR?
   s"  --> <input>:8:1" XPK-ERR?
   s" 8 | constant K" XPK-ERR?
   s"   | ^^^^^^^^ takes one cell" XPK-ERR?
   s"   = help: define a word that leaves the whole value, `: K ( -- pt:point ) ... ;`, in place of the constant"
   XPK-ERR? ;

\ `constant` on an empty stack is rejected at the keyword, before it takes a cell.
: XPK-EMPTY-CONSTANT ( -- )
   s" top-level constant on an empty stack" T-LABEL
   SB-RESET s" constant K" XPK-LINE  SB$ XPK-RUN-STDIN
   70 XPK-ASSERT-RC
   s" error[E-INPUT-UNDERFLOW]: `constant` takes the value `K` names, and the stack is empty"
   XPK-ERR?
   s"  --> <input>:1:1" XPK-ERR?
   s" 1 | constant K" XPK-ERR?
   s"   | ^^^^^^^^ takes one cell" XPK-ERR?
   s"   = help: push the value before `constant`, as `0 constant K`" XPK-ERR? ;

\ A `constant` that took the cell above a point leaves the point on top: the
\ next `constant` is rejected too.
: XPK-PT-CONSTANTS ( -- )
   s" top-level constant after a constant over a point" T-LABEL
   SB-RESET XPK-PT-LINES
   s" 7 constant SEVEN constant K" XPK-LINE  SB$ XPK-RUN-STDIN
   70 XPK-ASSERT-RC
   s" error[E-LAYOUT-VALUE]: `constant` would take one cell of `pt:point`, a value held in more than one cell"
   XPK-ERR?
   s"  --> <input>:8:18" XPK-ERR?
   s" 8 | 7 constant SEVEN constant K" XPK-ERR?
   s"   |                  ^^^^^^^^ takes one cell" XPK-ERR?
   s"   = help: define a word that leaves the whole value, `: K ( -- pt:point ) ... ;`, in place of the constant"
   XPK-ERR? ;

\ At top level each transport primitive over a point, and `constant` over a
\ point or on an empty stack, is rejected before it runs, naming itself.
: XPK-WIDE-TAKE ( -- )
   s" dup" XPK-PT-XPORT  s" swap" XPK-PT-XPORT  s" over" XPK-PT-XPORT
   s" nip" XPK-PT-XPORT  s" tuck" XPK-PT-XPORT  s" rot" XPK-PT-XPORT
   s" -rot" XPK-PT-XPORT  s" 2dup" XPK-PT-XPORT  s" 2drop" XPK-PT-XPORT
   s" 2swap" XPK-PT-XPORT  s" 2over" XPK-PT-XPORT  s" 2>r" XPK-PT-XPORT
   XPK-PT-CONSTANT XPK-EMPTY-CONSTANT XPK-PT-CONSTANTS ;

: XPK-PT-DROP ( str str -- ) {: w:str a:str :}
   w T-LABEL
   SB-RESET XPK-PT-LINES  a XPK-LINE  SB$ XPK-RUN-STDIN
   0 XPK-ASSERT-RC  s" 100" XPK-OUT? ;

: XPK-LT-LINES ( -- )
   s" package LT" XPK-LINE
   s" public" XPK-LINE
   s" DEFLINEAR LT:tok" XPK-LINE
   s" private" XPK-LINE
   s" LINEAR: MINT ( n -- LT:tok )" XPK-LINE
   s" public" XPK-LINE
   s" : NEW ( n -- LT:tok ) MINT ;" XPK-LINE
   s" ;package" XPK-LINE ;

: XPK-LT-DROP ( -- )
   s" top-level drop of a linear token" T-LABEL
   SB-RESET XPK-LT-LINES
   s" 5 LT:NEW drop" XPK-LINE
   SB$ XPK-RUN-STDIN
   70 XPK-ASSERT-RC
   s" error[E-LINEAR-DROP]: a linear value is discarded here" XPK-ERR?
   s" ^^^^ linear value dropped" XPK-ERR? ;

\ A constant would hand its linear token to every use.
: XPK-LT-CONSTANT ( -- )
   s" top-level constant of a linear token" T-LABEL
   SB-RESET XPK-LT-LINES
   s" 5 LT:NEW constant K K ." XPK-LINE
   SB$ XPK-RUN-STDIN
   70 XPK-ASSERT-RC
   s" error[E-MISMATCH]: `constant` takes a; the stack holds LT:tok" XPK-ERR?
   s" ^^^^^^^^ takes a" XPK-ERR? ;

\ An item of open width has no cell count to drop.
: XPK-OPEN-DROP ( -- )
   s" top-level drop of a value of open width" T-LABEL
   SB-RESET
   s" SUMTYPE myopt<a> VARIANT none ;VARIANT VARIANT some a ;VARIANT ;SUMTYPE" XPK-LINE
   s" : XPK-OPEN ( -- myopt<a> ) MYOPT:NONE ;" XPK-LINE
   s" XPK-OPEN drop" XPK-LINE
   SB$ XPK-RUN-STDIN
   70 XPK-ASSERT-RC
   s" error[E-LAYOUT-VALUE]: `drop` cannot drop `myopt<a>`, a value whose cell count is not known here"
   XPK-ERR?
   s"  --> <input>:3:10" XPK-ERR?
   s" 3 | XPK-OPEN drop" XPK-ERR?
   s"   |          ^^^^ cell count not known" XPK-ERR?
   s"   = help: leave the value from a word whose effect gives `myopt<a>` concrete type arguments, as `( -- myopt<n> )`"
   XPK-ERR? ;

\ `drop` over a point, and over one a top-level `catch` left stale, empties the
\ row, so `depth` runs; a linear token's `drop` is rejected as in a body, and
\ one of open width is rejected.
: XPK-WIDE-DROP ( -- )
   s" top-level drop of a point" s" drop depth 100 + . cr" XPK-PT-DROP
   s" top-level drop of a stale point"
   s" ' PT:SMASH catch drop drop depth 100 + . cr" XPK-PT-DROP
   XPK-LT-DROP  XPK-LT-CONSTANT  XPK-OPEN-DROP ;

\ A user's global `drop`, defined after `undefine drop`, runs once, as any word.
: XPK-USER-DROP ( -- )
   s" a user's global drop runs once at top level" T-LABEL
   SB-RESET
   s" undefine drop : drop ( n n -- ) + . cr ;" XPK-LINE
   s" 1 2 drop depth 100 + . cr" XPK-LINE
   SB$ XPK-RUN-STDIN
   0 XPK-ASSERT-RC  s" 3" XPK-OUT?  s" 100" XPK-OUT? ;

\ A word whose effect carries the point keeps it whole at top level: run by
\ `evaluate`, by a tick and `execute`, and as a `does>` child, then taken by
\ one word, so the load ends clean.
: XPK-WIDE-KEEP ( -- )
   s" top-level evaluate, execute and a does> child keep a point whole" T-LABEL
   SB-RESET XPK-PT-LINES
   s" : XPK-SAME ( PT:point -- PT:point ) ;" XPK-LINE
   s" : XPK-SUM ( PT:point -- n ) PT-POINT:UNMAKE + ;" XPK-LINE
   s" : XPK-KEEPS ( -- ) create does> ( PT:point -- PT:point ) drop ;" XPK-LINE
   s" XPK-KEEPS XPK-KEPT" XPK-LINE
   S\" s\" XPK-SAME\" evaluate" XPK-LINE
   s" ' XPK-SAME execute" XPK-LINE
   s" XPK-KEPT" XPK-LINE
   s" XPK-SUM 100 + . cr" XPK-LINE
   SB$ XPK-RUN-STDIN
   0 XPK-ASSERT-RC  s" 105" XPK-OUT? ;

T-RESET
XPK-PREPARE
XPK-POSITIVES
XPK-NEGATIVES
XPK-READERS
XPK-BASES
XPK-FLAG-CELLS
XPK-WIDE-PARITY
XPK-WIDE-TAKE
XPK-WIDE-DROP
XPK-USER-DROP
XPK-WIDE-KEEP
XPK-GLOBAL
XPK-DECL
XPK-CLEANUP
T-REPORT
s" export-package: ok" type cr
