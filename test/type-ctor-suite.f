\ type-ctor-suite.f — generated-constructor suite.
\ A constructor word pushes its payload cells, M-p zero pads, then the tag.
\
\ A parametric family's value is one logical cell while its arguments are
\ variables; where an instantiation proves them non-linear it expands to its
\ hidden fields at the concrete boundary, and a linear instantiation is rejected.
\ UNMAKE's open input takes in the caller's hidden cells the same way. A nested
\ application is as wide as its family at its arguments' widths, each parameter
\ one cell at declaration and its argument's width under a term. Products and
\ structures carry no tag, so their whole width is payload and they need no
\ extra pads. A tagged sum reserves its declared width: pass 1 emits pads for
\ the declared width, and the checker records each call site's extra pads
\ (instantiated minus declared) for pass 2 to add. An inner bundle carries its
\ own pads from its own construct site; the outer construct or MATCH adds only
\ the outer difference. Pass 2 can only add pads, so a variant that needs fewer
\ than its declared share (negative extra) fails closed.
\
\ A generated MAKE or SOME takes each family argument its payloads on the stack
\ carry from them, and leaves any other to its consumer; UNMAKE runs the same
\ step backwards, seeded only from the live value it takes apart. A quotation
\ body has no live input, so a quoted UNMAKE checks through the stored effect
\ and fails closed at a wide instantiation, while a quoted MAKE leaves its open
\ arguments to its caller. A width still open at the definition's end is one cell.

require src/lib/adt/result.f
require src/lib/string.f
require src/lib/test/assert.f

using TYPE-DECL

T-RESET

TYPED-VARIABLE TCE-A ^u8   variable TCE-U
: TCE-GO ( -- )
   TCE-A @ TCE-U @ >str evaluate-closed ;
: TCE-CATCH ( str -- n )
   dup STR:LEN TCE-U ! STR:DATA TCE-A !
   [: TCE-GO ;] catch ;
: TCE-PROTECTED ( str -- )   \ the text is rejected with E-CTOR-PROTECTED
   REJECTION:CAPTURE  TCE-CATCH 70 T=
   REJECTION:BUFFER$ s" error[E-CTOR-PROTECTED]" STR:CONTAINS? TTRUE
   REJECTION:BUFFER-OFF ;

\ An engine family's generated word is protected before anything names the family.
s" undefine PCAP-CAPTURED:MAKE" TCE-PROTECTED

: TWX-MULTI-ERR-BEGIN ( -- ) CHECK:MULTI-ERR-BEGIN ;
: TWX-MULTI-ERR-END ( -- n ) CHECK:MULTI-ERR-END ;

SUMTYPE zres
  VARIANT ok  n ;VARIANT
  VARIANT err n ;VARIANT
;SUMTYPE
\ Variants spelled like stack words: declared early so every later body that
\ uses bare dup/swap proves the qualified def records no bare-global effect row.
SUMTYPE zwv
  VARIANT dup n ;VARIANT
  VARIANT swap  ;VARIANT
;SUMTYPE

: ZMK-OK ( n -- zres ) ZRES:OK ;
: ZMK-ERR ( n -- zres ) ZRES:ERR ;
s" GEN-CONCRETE" type cr

s" ZB1 ( -- zres ) ZRES:OK" CHECK-QUIET-CANDIDATE! 0 T=
s" ZB2 ( ^u8 -- zres ) ZRES:OK" CHECK-QUIET-CANDIDATE! 0 T=
\ raw cells cannot forge a layout value.
s" ZB3 ( n -- zres ) 0" CHECK-QUIET-CANDIDATE! 0 T=
s" ZB4 ( n n -- zres )" CHECK-QUIET-CANDIDATE! 0 T=

SUMTYPE zmix
  VARIANT small n ;VARIANT
  VARIANT big ^u8 n n ;VARIANT
;SUMTYPE
: ZMK-SMALL ( n -- zmix ) ZMIX:SMALL ;
: ZMK-BIG ( ^u8 n n -- zmix ) ZMIX:BIG ;
s" GEN-MIX" type cr
s" ZB5 ( n n -- zmix ) ZMIX:BIG" CHECK-QUIET-CANDIDATE! 0 T=

SUMTYPE zen
  VARIANT lit  ;VARIANT
  VARIANT dark ;VARIANT
;SUMTYPE
: ZMK-LIT ( -- zen ) ZEN:LIT ;
: ZMK-DARK ( -- zen ) ZEN:DARK ;
s" GEN-ENUM" type cr

SUMTYPE zopt
  VARIANT none   ;VARIANT
  VARIANT some n ;VARIANT
;SUMTYPE
: ZMK-NONE ( -- zopt ) ZOPT:NONE ;
: ZMK-SOME ( n -- zopt ) ZOPT:SOME ;
s" GEN-OPT" type cr

\ in-package public family: constructor package derives from (pkg, tail) and
\ the words are callable from global scope; declaring-package state survives.
package zpub
public
SUMTYPE tres
  VARIANT yes n ;VARIANT
;SUMTYPE
private
NEWTYPE zonly<a>
;package
: ZMK-YES ( n -- zpub:tres ) ZPUB-TRES:YES ;
s" GEN-PKG" type cr
SUMTYPE zafter
  VARIANT one n ;VARIANT
;SUMTYPE
: ZMK-ONE ( n -- zafter ) ZAFTER:ONE ;
s" GEN-AFTER" type cr

\ Escaped constructor packages are called by their readable names across
\ packages, including spellings longer than 32 bytes.
package evx
public
SUMTYPE certify-slot
  VARIANT certify-got n ;VARIANT
  VARIANT certify-none ;VARIANT
;SUMTYPE
private
;package
: EVX-MK-GOT  ( n -- evx:certify-slot ) EVX-CERTIFY--SLOT:CERTIFY-GOT ;
: EVX-MK-NONE (   -- evx:certify-slot ) EVX-CERTIFY--SLOT:CERTIFY-NONE ;
s" EVX-GET ( n -- evx:certify-slot ) EVX-CERTIFY--SLOT:CERTIFY-GOT"  CHECK-QUIET-CANDIDATE! -1 T=
s" EVX-NON (   -- evx:certify-slot ) EVX-CERTIFY--SLOT:CERTIFY-NONE" CHECK-QUIET-CANDIDATE! -1 T=
s" EVX-BAD ( ^u8 -- evx:certify-slot ) EVX-CERTIFY--SLOT:CERTIFY-GOT" CHECK-QUIET-CANDIDATE! 0 T=

package verylongpackagename
public
SUMTYPE resultresultr
  VARIANT one n ;VARIANT
;SUMTYPE
;package
: LONG-MK-ONE ( n -- verylongpackagename:resultresultr ) VERYLONGPACKAGENAME-RESULTRESULTR:ONE ;
s" LONG-GET ( n -- verylongpackagename:resultresultr ) VERYLONGPACKAGENAME-RESULTRESULTR:ONE" CHECK-QUIET-CANDIDATE! -1 T=
s" GEN-LONG-CTOR" type cr

SUMTYPE zpar<a>
  VARIANT psome a ;VARIANT
;SUMTYPE
s" ZB6 ( n -- zpar<n> ) ZPAR:PSOME" CHECK-QUIET-CANDIDATE! -1 T=

SUMTYPE zpoly<a,b>
  VARIANT ok  a ;VARIANT
  VARIANT err b ;VARIANT
;SUMTYPE
: ZPMK-OK ( n -- zpoly<n,n> ) ZPOLY:OK ;
: ZPMK-ERR ( n -- zpoly<n,n> ) ZPOLY:ERR ;
: ZPMK-PTR ( ^u8 -- zpoly<^u8,n> ) ZPOLY:OK ;
: ZPMK-G ( a -- zpoly<a,b> ) ZPOLY:OK ;
: ZPMK-USE ( n -- zpoly<n,n> ) ZPMK-G ;
s" GEN-POLY" type cr
SUMTYPE zpmix<a,b>
  VARIANT small a ;VARIANT
  VARIANT big a b n ;VARIANT
;SUMTYPE
: ZPMK-SMALL ( n -- zpmix<n,n> ) ZPMIX:SMALL ;
: ZPMK-BIG ( n n n -- zpmix<n,n> ) ZPMIX:BIG ;
s" GEN-POLY-MIX" type cr
s" ZP1 ( -- zpoly<n,n> ) ZPOLY:OK" CHECK-QUIET-CANDIDATE! 0 T=
s" ZP2 ( ^u8 -- zpoly<n,n> ) ZPOLY:OK" CHECK-QUIET-CANDIDATE! 0 T=
s" ZP3 ( n -- zpoly<n,n> ) 0" CHECK-QUIET-CANDIDATE! 0 T=
\ cross-family bundles cannot alias: a zpmix result is not a zpoly.
s" ZP4 ( n -- zpoly<n,n> ) ZPMIX:SMALL" CHECK-QUIET-CANDIDATE! 0 T=
s" ZP5 ( own -- zpoly<own,n> ) ZPOLY:OK" CHECK-QUIET-CANDIDATE! 0 T=
s" ZP6 ( zpoly<own,n> -- zpoly<own,n> )" CHECK-QUIET-CANDIDATE! 0 T=
s" ZP7 ( own -- zpoly<own,n> ) ZPMK-G" CHECK-QUIET-CANDIDATE! 0 T=
\ A copy of a result whose argument is still open takes the width the declared
\ output decides; an output that decides it linear rejects the copy.
DEFLINEAR zplin
s" ZP8 ( n -- zpoly<n,n> zpoly<n,n> ) ZPOLY:OK dup" CHECK-QUIET-CANDIDATE! -1 T=
s" ZP8-LIN ( n -- zpoly<n,zplin> zpoly<n,zplin> ) ZPOLY:OK dup" CHECK-QUIET-CANDIDATE! 0 T=

\ a private family has no constructor package: its words are private.
package zp8
private
SUMTYPE zsec
  VARIANT hide n ;VARIANT
;SUMTYPE
;package
s" ZB7 ( n -- n ) ZP8-ZSEC:HIDE" CHECK-QUIET-CANDIDATE! 0 T=   \ undefined word -> rejected

\ rejected declarations generate nothing: a duplicate family neither redefines
\ nor duplicates the existing constructor words (load survives = proof).
TWX-MULTI-ERR-BEGIN
s" SUMTYPE zres VARIANT no n ;VARIANT ;SUMTYPE" TCE-CATCH 0 T=
TWX-MULTI-ERR-END 1 T=
: ZMK-OK2 ( n -- zres ) ZRES:OK ;
s" DUP-DECL-SAFE" type cr

TWX-MULTI-ERR-BEGIN
s" SUMTYPE zlin VARIANT keep own ;VARIANT ;SUMTYPE" TCE-CATCH 0 T=
TWX-MULTI-ERR-END 1 T=

s" package zres" TCE-PROTECTED
s" package ZRES" TCE-PROTECTED
s" package Zres" TCE-PROTECTED
s" package zok ;package" TCE-CATCH 0 T=
\ undefine of a generated word rejects before retirement...
s" undefine ZRES:OK" TCE-PROTECTED
s" undefine zres:ok" TCE-PROTECTED
\ ...and the constructor is still fully usable afterwards.
: ZMK-OK3 ( n -- zres ) ZRES:OK ;
s" UNDEF-SAFE" type cr
\ a new tail in a generated package rejects in the checker.
s" : ZRES:EXTRA ( -- n ) 1 ;" TCE-PROTECTED
s" : ZRES:EXTRA2 1 ;" TCE-PROTECTED
: ZDOOMED ( -- n ) 5 ;
s" undefine ZDOOMED" TCE-CATCH 0 T=

\ Operand capture runs before locals and word lookup, so family/variant tokens
\ never resolve as either.
s" CN1 ( n -- zres ) construct zres ok" CHECK-QUIET-CANDIDATE! -1 T=
s" CN2 ( n -- zres ) construct ZRES OK" CHECK-QUIET-CANDIDATE! -1 T=
s" CN3 ( ^u8 n n -- zmix ) construct zmix big" CHECK-QUIET-CANDIDATE! -1 T=
s" CN4 ( n -- zmix ) construct zmix small" CHECK-QUIET-CANDIDATE! -1 T=
s" CN5 ( -- zopt ) construct zopt none" CHECK-QUIET-CANDIDATE! -1 T=
s" CN6 ( n -- zpar<n> ) construct zpar psome" CHECK-QUIET-CANDIDATE! -1 T=
s" CN7 ( ^u8 -- zpoly<^u8,n> ) construct zpoly ok" CHECK-QUIET-CANDIDATE! -1 T=
s" CN8 ( n n -- zres ) {: ok:n :} construct zres ok" CHECK-QUIET-CANDIDATE! -1 T=
s" CN9 ( n -- zres ) [: construct zres ok ;] execute" CHECK-QUIET-CANDIDATE! -1 T=
s" CONSTRUCT-OK" type cr
s" CB3 ( n -- zres ) construct zres some" CHECK-QUIET-CANDIDATE! 0 T=   \ zopt's variant
s" CB6 ( n -- zres ) construct" CHECK-QUIET-CANDIDATE! 0 T=
s" CB7 ( ^u8 -- zres ) construct zres ok" CHECK-QUIET-CANDIDATE! 0 T=
s" CB8 ( -- zres ) construct zres ok" CHECK-QUIET-CANDIDATE! 0 T=
s" CB9 ( n n -- zmix ) construct zmix big" CHECK-QUIET-CANDIDATE! 0 T=
s" CB10 ( n -- zres ) exit construct zres ok" CHECK-QUIET-CANDIDATE! 0 T=   \ dead path
s" CB11 ( ^u8 -- zpoly<n,n> ) construct zpoly ok" CHECK-QUIET-CANDIDATE! 0 T=
s" CB12 ( n -- zpoly<n,n> zpoly<n,n> ) construct zpoly ok dup" CHECK-QUIET-CANDIDATE! -1 T=
s" CB12-LIN ( n -- zpoly<n,zplin> zpoly<n,zplin> ) construct zpoly ok dup" CHECK-QUIET-CANDIDATE! 0 T=
s" CN10 ( n -- zwv ) construct zwv dup" CHECK-QUIET-CANDIDATE! -1 T=
s" CN11 ( -- zwv ) construct zwv swap" CHECK-QUIET-CANDIDATE! -1 T=
s" CONSTRUCT-BAD" type cr

\ qualified defs record only ( pkg, tail ) PUBLIC: no bare-global tail.
\ 1) bare dup/swap bind the PRIMS, not zwv's ZWV:DUP/ZWV:SWAP words.
s" LK1 ( n n -- n n ) swap" CHECK-QUIET-CANDIDATE! -1 T=
s" LK2 ( n -- n n ) dup"    CHECK-QUIET-CANDIDATE! -1 T=
\ 2) a plain qualified colon def leaves bare `lkw` undefined (rejected 0).
: lkpkg:lkw ( n -- n ) 1 + ;
s" LK3 ( n -- n ) lkw"       CHECK-QUIET-CANDIDATE! 0 T=
\ 3) the qualified spelling resolves.
s" LK4 ( n -- n ) lkpkg:lkw" CHECK-QUIET-CANDIDATE! -1 T=
s" LEAK-FIX" type cr
\ ownership: in-package resolution for public AND private families; outside
\ the package neither the bare nor the qualified family token resolves.
package cnpub
public
SUMTYPE cnres
  VARIANT yes n ;VARIANT
;SUMTYPE
s" CP1 ( n -- cnres ) construct cnres yes" CHECK-QUIET-CANDIDATE! -1 T=
private
SUMTYPE cnsec
  VARIANT hide n ;VARIANT
;SUMTYPE
s" CP2 ( n -- cnsec ) construct cnsec hide" CHECK-QUIET-CANDIDATE! -1 T=
;package
s" CB13 ( n -- cnpub:cnres ) construct cnres yes" CHECK-QUIET-CANDIDATE! 0 T=
s" CB14 ( n -- cnpub:cnres ) construct cnpub:cnres yes" CHECK-QUIET-CANDIDATE! 0 T=
s" CP3 ( n -- cnpub:cnres ) CNPUB-CNRES:YES" CHECK-QUIET-CANDIDATE! -1 T=   \ the public cross-package path
\ A part is its package's code: cnpub's part cnin constructs both its families,
\ and a part of another package neither.
package cnpub
package cnin
s" CP4 ( n -- cnres ) construct cnres yes" CHECK-QUIET-CANDIDATE! -1 T=
s" CP5 ( n -- cnsec ) construct cnsec hide" CHECK-QUIET-CANDIDATE! -1 T=
public
: HIDE ( n -- n ) construct cnsec hide MATCH cnsec hide OF ENDOF ;MATCH ;
private
;package
public
: PART-HIDE ( n -- n ) cnin:HIDE ;
private
;package
5 cnpub:PART-HIDE 5 T=
package zp8
package cnin
s" CB15 ( n -- cnpub:cnres ) construct cnres yes" CHECK-QUIET-CANDIDATE! 0 T=
;package
;package
s" CONSTRUCT-OWN" type cr

\ Product generated words: a PUBLIC product publishes empty-bodied PKG:MAKE and
\ PKG:UNMAKE, since its value is its field cells in slot order (no tag).
STRUCTURE zpt
  FIELD x n
  FIELD y n
;STRUCTURE
: ZPT-MK ( n n -- zpt ) ZPT:MAKE ;
: ZPT-UN ( zpt -- n n ) ZPT:UNMAKE ;
: ZPT-RT ( -- n n ) 3 4 ZPT:MAKE ZPT:UNMAKE ;
s" GEN-PRODUCT" type cr
\ make/unmake are physical no-ops: slot0 deepest (x=3 under y=4).
ZPT-RT 4 T= 3 T=
: ZPT-X ( zpt -- n ) ZPT:UNMAKE drop ;
: ZPT-Y ( zpt -- n ) ZPT:UNMAKE nip ;
: ZPT-RTX ( -- n ) 7 9 ZPT:MAKE ZPT-X ;
: ZPT-RTY ( -- n ) 7 9 ZPT:MAKE ZPT-Y ;
ZPT-RTX 7 T=
ZPT-RTY 9 T=
\ raw cells cannot forge a product and a bundle cannot split without UNMAKE.
s" PB1 ( n -- zpt ) ZPT:MAKE" CHECK-QUIET-CANDIDATE! 0 T=
s" PB2 ( ^u8 n -- zpt ) ZPT:MAKE" CHECK-QUIET-CANDIDATE! 0 T=
s" PB3 ( n n -- zpt )" CHECK-QUIET-CANDIDATE! 0 T=
s" PB4 ( zpt -- n n )" CHECK-QUIET-CANDIDATE! 0 T=
s" PB5 ( zpt -- zpt zpt ) dup" CHECK-QUIET-CANDIDATE! -1 T=
STRUCTURE zbuf
  FIELD cap n
  FIELD raw ^u8
;STRUCTURE
: ZBUF-MK ( n ^u8 -- zbuf ) ZBUF:MAKE ;
: ZBUF-UN ( zbuf -- n ^u8 ) ZBUF:UNMAKE ;
s" GEN-PRODUCT-PTR" type cr
STRUCTURE zpr<a,b>
  FIELD fst a
  FIELD snd b
;STRUCTURE
: ZPR-MK ( n n -- zpr<n,n> ) ZPR:MAKE ;
: ZPR-UN ( zpr<n,n> -- n n ) ZPR:UNMAKE ;
: ZPR-G ( a b -- zpr<a,b> ) ZPR:MAKE ;
: ZPR-GUN ( zpr<a,b> -- a b ) ZPR:UNMAKE ;
: ZPR-USE ( n -- zpr<n,n> ) 5 ZPR-G ;
: ZPR-RT ( -- n n ) 2 8 ZPR:MAKE ZPR:UNMAKE ;
ZPR-RT 8 T= 2 T=
s" GEN-PRODUCT-POLY" type cr
s" PP1 ( ^u8 -- zpr<n,n> ) 0 swap ZPR:MAKE" CHECK-QUIET-CANDIDATE! 0 T=
s" PP2 ( n n -- zpt ) ZPR:MAKE" CHECK-QUIET-CANDIDATE! 0 T=
s" PL1 ( own n -- zpr<own,n> ) ZPR:MAKE" CHECK-QUIET-CANDIDATE! 0 T=
s" PL2 ( zpr<own,n> -- zpr<own,n> )" CHECK-QUIET-CANDIDATE! 0 T=
s" PL3 ( zpr<own,n> -- own n ) ZPR:UNMAKE" CHECK-QUIET-CANDIDATE! 0 T=
\ in-package public product: derived package, callable from global scope,
\ package state survives generation.
package zppk
public
STRUCTURE prow
  FIELD v n
;STRUCTURE
;package
: ZPPK-MK ( n -- zppk:prow ) ZPPK-PROW:MAKE ;
: ZPPK-UN ( zppk:prow -- n ) ZPPK-PROW:UNMAKE ;
s" GEN-PRODUCT-PKG" type cr
\ a private product has no constructor package: its words are the package's
\ private PHID-MAKE and PHID-UNMAKE.
package zpsec
private
STRUCTURE phid
  FIELD v n
;STRUCTURE
;package
s" PS1 ( n -- n ) ZPSEC-PHID:MAKE" CHECK-QUIET-CANDIDATE! 0 T=   \ undefined word -> rejected
s" package zpt" TCE-PROTECTED
s" package ZPT" TCE-PROTECTED
s" undefine ZPT:MAKE" TCE-PROTECTED
s" undefine zpt:unmake" TCE-PROTECTED
: ZPT-MK2 ( n n -- zpt ) ZPT:MAKE ;
s" PRODUCT-PROTECTED" type cr

\ The adversarials' compile-hook stderr is expected.
STRUCTURE clw2 FIELD x n FIELD y n ;STRUCTURE
SUMTYPE clopt<a> VARIANT none ;VARIANT VARIANT some a ;VARIANT ;SUMTYPE
s" : CLFC1 ( -- clopt<clw2> ) CLOPT:NONE ;" TCE-CATCH 0 T=
s" : CLFC2 ( -- clopt<clw2> ) construct clopt none ;" TCE-CATCH 0 T=
s" : CLFC3 ( n -- clopt<n> ) CLOPT:SOME ;" TCE-CATCH 0 T=
\ runtime round-trips assert the exact payload cells: generated ctor (extra=0
\ SOME, extra=1 NONE), raw `construct` NONE, and MATCH's arg-aware payload skip.
: CLFC-SOME ( n n -- clopt<clw2> ) CLW2:MAKE CLOPT:SOME ;
: CLFC-NONEG ( -- clopt<clw2> ) CLOPT:NONE ;
: CLFC-NONER ( -- clopt<clw2> ) construct clopt none ;
: CLFC-GET ( clopt<clw2> -- n ) MATCH clopt none OF 999 ENDOF some OF CLW2:UNMAKE + ENDOF ;MATCH ;
: CLFC-RT-SOME ( -- n ) 3 4 CLFC-SOME CLFC-GET ;
: CLFC-RT-NONEG ( -- n ) CLFC-NONEG CLFC-GET ;
: CLFC-RT-NONER ( -- n ) CLFC-NONER CLFC-GET ;
CLFC-RT-SOME 7 T=
CLFC-RT-NONEG 999 T=
CLFC-RT-NONER 999 T=
\ named payload products: result<clw2,n> (W=2 ok payload + cell err) and
\ option<clfs3> (W=3 payload).
STRUCTURE clfs3 FIELD a n FIELD b n FIELD c n ;STRUCTURE
SUMTYPE clfres<a,b> VARIANT ok a ;VARIANT VARIANT err b ;VARIANT ;SUMTYPE
: CLFC-ROK ( n n -- clfres<clw2,n> ) CLW2:MAKE CLFRES:OK ;
: CLFC-RERR ( n -- clfres<clw2,n> ) CLFRES:ERR ;
: CLFC-RGET ( clfres<clw2,n> -- n ) MATCH clfres ok OF CLW2:UNMAKE + ENDOF err OF ENDOF ;MATCH ;
: CLFC-RT-OK ( -- n ) 5 6 CLFC-ROK CLFC-RGET ;
: CLFC-RT-ERR ( -- n ) 77 CLFC-RERR CLFC-RGET ;
CLFC-RT-OK 11 T=
CLFC-RT-ERR 77 T=
: CLFC-S3SOME ( n n n -- clopt<clfs3> ) CLFS3:MAKE CLOPT:SOME ;
: CLFC-S3NONE ( -- clopt<clfs3> ) CLOPT:NONE ;
: CLFC-S3GET ( clopt<clfs3> -- n ) MATCH clopt none OF -1 ENDOF some OF CLFS3:UNMAKE + + ENDOF ;MATCH ;
: CLFC-RT-S3 ( -- n ) 1 2 3 CLFC-S3SOME CLFC-S3GET ;
: CLFC-RT-SN ( -- n ) CLFC-S3NONE CLFC-S3GET ;
CLFC-RT-S3 6 T=
CLFC-RT-SN -1 T=
\ outer clopt<clfres<n,n>> (W=3) over inner clfres<n,n> (W=2): SOME(ok/err), NONE
\ (generated + raw construct), nested MATCH destructure.
: CN-IOK ( n -- clfres<n,n> ) CLFRES:OK ;
: CN-IERR ( n -- clfres<n,n> ) CLFRES:ERR ;
: CN-SOME ( clfres<n,n> -- clopt<clfres<n,n>> ) CLOPT:SOME ;
: CN-NONE ( -- clopt<clfres<n,n>> ) CLOPT:NONE ;
: CN-NONER ( -- clopt<clfres<n,n>> ) construct clopt none ;
: CN-GET ( clopt<clfres<n,n>> -- n ) MATCH clopt none OF 999 ENDOF some OF MATCH clfres ok OF ENDOF err OF 10 + ENDOF ;MATCH ENDOF ;MATCH ;
: CN-RT-SOMEOK ( -- n ) 5 CN-IOK CN-SOME CN-GET ;
: CN-RT-SOMEERR ( -- n ) 7 CN-IERR CN-SOME CN-GET ;
: CN-RT-NONE ( -- n ) CN-NONE CN-GET ;
: CN-RT-NONER ( -- n ) CN-NONER CN-GET ;
CN-RT-SOMEOK 5 T=
CN-RT-SOMEERR 17 T=
CN-RT-NONE 999 T=
CN-RT-NONER 999 T=
\ deeper: a product leaf inside the nesting (clopt<clfres<clw2,n>>, W=4).
: CND-IOK ( n n -- clfres<clw2,n> ) CLW2:MAKE CLFRES:OK ;
: CND-SOME ( clfres<clw2,n> -- clopt<clfres<clw2,n>> ) CLOPT:SOME ;
: CND-NONE ( -- clopt<clfres<clw2,n>> ) CLOPT:NONE ;
: CND-GET ( clopt<clfres<clw2,n>> -- n ) MATCH clopt none OF 999 ENDOF some OF MATCH clfres ok OF CLW2:UNMAKE + ENDOF err OF ENDOF ;MATCH ENDOF ;MATCH ;
: CND-RT-SOME ( -- n ) 3 4 CND-IOK CND-SOME CND-GET ;
: CND-RT-NONE ( -- n ) CND-NONE CND-GET ;
CND-RT-SOME 7 T=
CND-RT-NONE 999 T=
\ A declared payload can itself be a nested application. Its published width
\ must include both inner tags, then construct and MATCH keep every cell.
SUMTYPE cnpayload
   VARIANT wrapped clopt<clfres<n,n>> ;VARIANT
   VARIANT nop ;VARIANT
;SUMTYPE
: CNP-WRAP ( clopt<clfres<n,n>> -- cnpayload ) CNPAYLOAD:WRAPPED ;
: CNP-GET ( cnpayload -- n ) MATCH cnpayload wrapped OF CN-GET ENDOF nop OF 999 ENDOF ;MATCH ;
: CNP-RT ( -- n ) 5 CN-IOK CN-SOME CNP-WRAP CNP-GET ;
CNP-RT 5 T=
SUMTYPE cnpayloadg<a>
   VARIANT wrapped clopt<clfres<a,n>> ;VARIANT
   VARIANT nop ;VARIANT
;SUMTYPE
: CNPG-WRAP ( clopt<clfres<clw2,n>> -- cnpayloadg<clw2> ) CNPAYLOADG:WRAPPED ;
: CNPG-GET ( cnpayloadg<clw2> -- n ) MATCH cnpayloadg wrapped OF CND-GET ENDOF nop OF 999 ENDOF ;MATCH ;
: CNPG-RT ( -- n ) 3 4 CND-IOK CND-SOME CNPG-WRAP CNPG-GET ;
CNPG-RT 7 T=
s" : CN-BADW ( clfres<n,n> -- clopt<clfres<clw2,n>> ) CLOPT:SOME ;" TCE-CATCH 70 T=
s" : CN-BADF ( clopt<n> -- clopt<clfres<n,n>> ) CLOPT:SOME ;" TCE-CATCH 70 T=
s" : CN-BADS ( n -- clopt<clfres<n,n>> ) CLOPT:SOME ;" TCE-CATCH 70 T=
s" : CN-TRUNC ( -- clopt<clfres<n,n>> ) CLOPT:SOME ;" TCE-CATCH 70 T=
\ An open inner var nothing decides is one cell, so a caller that binds it
\ wider is rejected at the call.
s" : CN-OPEN ( clfres<n,a> -- clopt<clfres<n,a>> ) CLOPT:SOME ;" TCE-CATCH 0 T=
s" : CN-OPEN-W ( clfres<n,clw2> -- clopt<clfres<n,clw2>> ) CN-OPEN ;" TCE-CATCH 70 T=
s" LOWER-WIDTH-AWARE-ROUNDTRIP" type cr

\ Asymmetric growth: when the widest-declared variant is not the widest
\ instantiated one, that variant needs fewer pad cells than the declared width
\ reserves (extra < 0). The positive-extra variant of the same family constructs,
\ so the construct reject isolates to the negative extra.
package XPAD-ASYM
public
STRUCTURE clx2 FIELD x n FIELD y n ;STRUCTURE
SUMTYPE clxg<a>
  VARIANT wtwo a a ;VARIANT
  VARIANT wthree n n n ;VARIANT
;SUMTYPE
private
\ clxg<clx2> (a = width 2): W = 1 + max(wtwo=4, wthree=3) = 5. wtwo extra = -1, wthree = +1.
s" CLXP ( clx2 clx2 -- clxg<clx2> ) construct clxg wtwo" CHECK-QUIET-CANDIDATE! 0 T=
s" : CLXG-BADTWO ( clx2 clx2 -- clxg<clx2> ) construct clxg wtwo ;" TCE-CATCH 70 T=
s" : CLXG-THREE ( n n n -- clxg<clx2> ) construct clxg wthree ;" TCE-CATCH 0 T=
\ The wtwo arm reads only its instantiated pads, so an exhaustive MATCH
\ certifies; its 2drop 0 avoids CLX2:UNMAKE, which inside XPAD-ASYM is
\ XPAD-ASYM-CLX2 and would itself throw rc 70.
s" : CLXG-GET ( clxg<clx2> -- n ) MATCH clxg wtwo OF 2drop 0 ENDOF wthree OF + + ENDOF ;MATCH ;" TCE-CATCH 0 T=
s" : CLXN-GET ( clxg<n> -- n ) MATCH clxg wtwo OF + ENDOF wthree OF + + ENDOF ;MATCH ;" TCE-CATCH 0 T=
: CLXG-RT ( -- n ) 1 2 3 CLXG-THREE CLXG-GET ;
CLXG-RT 6 T=
\ XPAD-WTHREE-W measures the depth delta of the certified CLXG-THREE bundle:
\ the certified width 5, the constructor's 4 declared cells and the pad the
\ lowering adds from the checker's facts. The bundle must be built through the
\ checked CLXG-THREE: an unchecked in-word `construct` has no facts and reads 4.
variable XPAD-D0
: XPAD-MARK ( -- ) depth XPAD-D0 ! ;
: XPAD-DELTA ( -- n ) depth XPAD-D0 @ - ;
: TWX-XPAD-DROP-BUNDLE ( clxg<clx2> n -- n ) nip ;
: XPAD-WTHREE-W ( -- n )
   XPAD-MARK 1 2 3 CLXG-THREE XPAD-DELTA TWX-XPAD-DROP-BUNDLE ;
XPAD-WTHREE-W 5 T=
s" LOWER-WIDTH-ASYM-FAILCLOSED" type cr
;package

\ Families use string-eval so the derived accessors resolve at global scope.
\ XPGW-RT runs the checked MAKE->UNMAKE round trip: the field values read
\ top-down (z=3, b=2, a=1) and the 5551 canary below the bundle prove content,
\ order and width.
s" STRUCTURE xpginr FIELD a n FIELD b n ;STRUCTURE" TCE-CATCH 0 T=
s" STRUCTURE xpg<a> FIELD u a FIELD z n ;STRUCTURE" TCE-CATCH 0 T=
s" XPGWIDE ( xpginr n -- xpg<xpginr> ) XPG:MAKE" CHECK-QUIET-CANDIDATE! -1 T=
s" XPGFLAT ( n n n -- xpg<xpginr> ) XPG:MAKE" CHECK-QUIET-CANDIDATE! 0 T=      \ flattened (a b z) is not (xpginr z): still fail-closed
s" XPGCONC ( n n -- xpg<n> ) XPG:MAKE" CHECK-QUIET-CANDIDATE! -1 T=
s" XPGUNW ( xpg<xpginr> -- xpginr n ) XPG:UNMAKE" CHECK-QUIET-CANDIDATE! -1 T=
s" XPGUNFLAT ( xpg<xpginr> -- n n n ) XPG:UNMAKE" CHECK-QUIET-CANDIDATE! 0 T=   \ flattened fields are not (xpginr z): still fail-closed
s" XPGUNC ( xpg<n> -- n n ) XPG:UNMAKE" CHECK-QUIET-CANDIDATE! -1 T=
s" XPGUNMIS ( xpginr n -- xpg<xpginr> ) XPG:UNMAKE" CHECK-QUIET-CANDIDATE! 0 T=  \ UNMAKE is not typed as MAKE
s" XPGUNQ ( xpg<xpginr> -- xpginr n ) [: XPG:UNMAKE ;] execute" CHECK-QUIET-CANDIDATE! 0 T=
s" XPGUNQBAD ( xpg<xpginr> -- n n n ) [: XPG:UNMAKE ;] execute" CHECK-QUIET-CANDIDATE! 0 T=  \ flattened fields still fail closed through the quotation
s" XPGMKQ ( xpginr n -- xpg<xpginr> ) [: XPG:MAKE ;] execute" CHECK-QUIET-CANDIDATE! -1 T=
s" XPGMKQSW ( xpginr n -- xpg<xpginr> ) [: swap swap XPG:MAKE ;] execute" CHECK-QUIET-CANDIDATE! -1 T=
\ A MAKE whose live payload is a signature var leaves that var open, so the
\ definition's end decides it one cell and a wide caller is rejected at the call.
s" : XPGMKV ( b n -- xpg<b> ) XPG:MAKE ;" TCE-CATCH 0 T=
: XPGMKV-RT ( -- ) 5551 7 8 XPGMKV XPG:UNMAKE 8 T= 7 T= 5551 T= ;
XPGMKV-RT
s" : XPGMKV-WIDE ( xpginr n -- xpg<xpginr> ) XPGMKV ;" TCE-CATCH 70 T=
\ A quoted MAKE that escapes its definition leaves its open width one cell.
s" : XPGMKE ( -- [ a n -- xpg<a> ] ) [: XPG:MAKE ;] ;" TCE-CATCH 0 T=
: XPGMKE-RT ( -- ) 5551 7 8 XPGMKE execute XPG:UNMAKE 8 T= 7 T= 5551 T= ;
XPGMKE-RT
s" : XPGMKE-WIDE ( xpginr n -- xpg<xpginr> ) XPGMKE execute ;" TCE-CATCH 70 T=
\ A quotation's fetch or store through an open pointee moves the pointee through
\ memory: a linear one is rejected at that `@` or `!`, a wide one is accepted.
package XPGLIN
public
DEFLINEAR xpglin
private
LINEAR: ERASE ( xpglin -- n )
LINEAR: MINT ( n -- xpglin )
public
: TAKE ( option<xpglin> -- n ) MATCH option none OF 0 ENDOF some OF ERASE ENDOF ;MATCH ;
: SOME ( n -- option<xpglin> ) MINT OPTION:SOME ;
;package
: XPGL-REJECTED ( str str -- ) {: src:str tok:str :}
   REJECTION:CAPTURE  true REJECTION:JSON!
   src TCE-CATCH 70 T=
   false REJECTION:JSON!
   REJECTION:BUFFER$ s\" \"code\":\"E-LINEAR-MEMORY\"" STR:CONTAINS? TTRUE
   REJECTION:BUFFER$ tok STR:CONTAINS? TTRUE
   REJECTION:BUFFER-OFF ;
s" : XPGL-PY ( ^option<xpglin> -- n ) [: @ XPGLIN:TAKE ;] execute ;"
   s\" \"token\":\"@\"" XPGL-REJECTED
s" : XPGL-PX ( ^option<xpglin> ^option<xpglin> -- ) [: swap @ swap ! ;] execute ;"
   s\" \"token\":\"@\"" XPGL-REJECTED
s" : XPGL-SAVE ( option<xpglin> ^option<xpglin> -- option<xpglin> ) [: tuck ! @ ;] execute ;"
   s\" \"token\":\"!\"" XPGL-REJECTED
s" : XPGL-PS ( ^option<xpglin> -- ) [: 5 XPGLIN:SOME swap ! ;] execute ;"
   s\" \"token\":\"!\"" XPGL-REJECTED
TYPED-VARIABLE XPGL-SRC xpginr
TYPED-VARIABLE XPGL-DST xpginr
s" : XPGL-FETCH ( ^xpginr -- xpginr ) [: @ ;] execute ;" TCE-CATCH 0 T=
s" : XPGL-MOVE ( ^xpginr ^xpginr -- ) [: swap @ swap ! ;] execute ;" TCE-CATCH 0 T=
: XPGL-RT ( -- )
   1 2 XPGINR:MAKE XPGL-SRC !
   5551 XPGL-SRC XPGL-FETCH XPGINR:UNMAKE 2 T= 1 T= 5551 T=
   XPGL-SRC XPGL-DST XPGL-MOVE
   5551 XPGL-DST @ XPGINR:UNMAKE 2 T= 1 T= 5551 T= ;
XPGL-RT
package XPAD-TAGLESS
: XPGW-MK ( xpginr n -- xpg<xpginr> ) XPG:MAKE ;
: XPGW-RT ( -- )
   5551 1 2 XPGINR:MAKE 3 XPGW-MK XPG:UNMAKE 3 T= XPGINR:UNMAKE 2 T= 1 T= 5551 T= ;
XPGW-RT
\ After the wide input is dropped, the xpg<n> an ordinary MAKE leaves has no
\ layout argument, so UNMAKE takes it apart through the stored effect, directly
\ and through a quotation.
: XPGW-DROP ( xpg<xpginr> -- n n )
   drop 7 8 XPG:MAKE XPG:UNMAKE ;
: XPGW-DROPQ ( xpg<xpginr> -- n n )
   drop 7 8 XPG:MAKE [: XPG:UNMAKE ;] execute ;
: XPGW-DROP-RT ( -- )
   5551 1 2 XPGINR:MAKE 3 XPGW-MK XPGW-DROP 8 T= 7 T= 5551 T=
   5551 1 2 XPGINR:MAKE 3 XPGW-MK XPGW-DROPQ 8 T= 7 T= 5551 T= ;
XPGW-DROP-RT
: XPGW-LIVE ( -- )
   5551 1 2 XPGINR:MAKE 3 XPG:MAKE XPG:UNMAKE 3 T= XPGINR:UNMAKE 2 T= 1 T= 5551 T=
   5551 1 2 XPGINR:MAKE OPTION:SOME
   MATCH option some OF XPGINR:UNMAKE - ENDOF none OF 0 ENDOF ;MATCH -1 T= 5551 T= ;
XPGW-LIVE
;package
\ A concrete instantiation that certifies proves the word resolves, so the wide
\ rc 70 is a negative-extra reject, not an undefined word.
s" STRUCTURE xw2 FIELD x n FIELD y n ;STRUCTURE" TCE-CATCH 0 T=
\ xst<xw2>: stable(n n n, declared 3) is sole argmax both ways; grow(a, declared 1) instantiates
\ to 2 -> extra(grow) = (3-2) - (3-1) = -1 (a non-widest variant that grows).
s" SUMTYPE xst<a> VARIANT stable n n n ;VARIANT VARIANT grow a ;VARIANT ;SUMTYPE" TCE-CATCH 0 T=
s" XSTC ( xw2 -- xst<xw2> ) construct xst grow" CHECK-QUIET-CANDIDATE! 0 T=
s" : XSTG-CONC ( n -- xst<n> ) XST:GROW ;" TCE-CATCH 0 T=
s" : XSTG-WIDE ( xw2 -- xst<xw2> ) XST:GROW ;" TCE-CATCH 70 T=
s" : XSTM ( xst<xw2> -- n ) MATCH xst grow OF 2drop 0 ENDOF stable OF + + ENDOF ;MATCH ;" TCE-CATCH 70 T=
\ tie: tbig wbig(n n n n, declared 4) / wsm(a a, declared 2) at xw2 -> both instantiate to 4
\ (INSTANTIATED TIE); extra(wsm) = (4-4) - (4-2) = -2.
s" SUMTYPE tbig<a> VARIANT wbig n n n n ;VARIANT VARIANT wsm a a ;VARIANT ;SUMTYPE" TCE-CATCH 0 T=
s" TBC ( xw2 xw2 -- tbig<xw2> ) construct tbig wsm" CHECK-QUIET-CANDIDATE! 0 T=
s" : TBWG-CONC ( n n -- tbig<n> ) TBIG:WSM ;" TCE-CATCH 0 T=
s" : TBWG-WIDE ( xw2 xw2 -- tbig<xw2> ) TBIG:WSM ;" TCE-CATCH 70 T=
s" : TBM ( tbig<xw2> -- n ) MATCH tbig wsm OF 2drop 2drop 0 ENDOF wbig OF + + + ENDOF ;MATCH ;" TCE-CATCH 70 T=
\ order independence: the same tie family with its variants declared in the
\ opposite order fails closed identically through the constructor and MATCH.
s" SUMTYPE tbig2<a> VARIANT wsm2 a a ;VARIANT VARIANT wbig2 n n n n ;VARIANT ;SUMTYPE" TCE-CATCH 0 T=
s" TB2C ( xw2 xw2 -- tbig2<xw2> ) construct tbig2 wsm2" CHECK-QUIET-CANDIDATE! 0 T=
s" : TB2G-WIDE ( xw2 xw2 -- tbig2<xw2> ) TBIG2:WSM2 ;" TCE-CATCH 70 T=
s" : TB2M ( tbig2<xw2> -- n ) MATCH tbig2 wsm2 OF 2drop 2drop 0 ENDOF wbig2 OF + + + ENDOF ;MATCH ;" TCE-CATCH 70 T=
s" TAGLESS-ARITH-KEEPS-FAILCLOSED" type cr

\ wnst's payload wopt<wres<n,n>> is 3 cells, so wnst is 4 wide and its store
\ takes all 4 cells NESTED pushes; wapplied<wleaf> carries wholder<wleaf>'s 3.
s" STRUCTURE wleaf FIELD left n FIELD right n ;STRUCTURE" TCE-CATCH 0 T=
s" STRUCTURE wholder<a> FIELD item a FIELD stamp n ;STRUCTURE" TCE-CATCH 0 T=
s" STRUCTURE wapplied<a> FIELD nest wholder<a> FIELD stamp n ;STRUCTURE" TCE-CATCH 0 T=
s" SUMTYPE wopt<a> VARIANT some a ;VARIANT VARIANT none ;VARIANT ;SUMTYPE" TCE-CATCH 0 T=
s" SUMTYPE wres<a,b> VARIANT ok a ;VARIANT VARIANT err b ;VARIANT ;SUMTYPE" TCE-CATCH 0 T=
s" SUMTYPE wnst VARIANT nested wopt<wres<n,n>> ;VARIANT VARIANT nop ;VARIANT ;SUMTYPE" TCE-CATCH 0 T=
s" STRUCTURE wsx<a> FIELD f init<a,wleaf> ;STRUCTURE" TCE-CATCH 0 T=

s" WAPMK ( wholder<wleaf> n -- wapplied<wleaf> ) WAPPLIED:MAKE" CHECK-QUIET-CANDIDATE! -1 T=
s" WAPFLAT ( wleaf n n -- wapplied<wleaf> ) WAPPLIED:MAKE" CHECK-QUIET-CANDIDATE! 0 T=
s" WAPMIS ( wholder<n> n -- wapplied<wleaf> ) WAPPLIED:MAKE" CHECK-QUIET-CANDIDATE! 0 T=
s" WNSTMK ( wopt<wres<n,n>> -- wnst ) WNST:NESTED" CHECK-QUIET-CANDIDATE! -1 T=
s" WNSTBAD ( wopt<n> -- wnst ) WNST:NESTED" CHECK-QUIET-CANDIDATE! 0 T=
\ An open argument leaves the width open only where the width reads it.
\ init's first argument is a scope (init<n,wleaf> is E-BAD-SIGNATURE), so a
\ signature names wsx only with its argument open. init reads just its element
\ slot, so wsx<a>'s width is closed: the row expands it and drop takes the
\ whole bundle.
\ wapplied<a>'s width reads a through wholder<a>: drop leaves a open, one cell,
\ so a caller that binds it wider is rejected at the call.
s" WSXDROP ( wsx<a> -- ) drop" CHECK-QUIET-CANDIDATE! -1 T=
s" WAPDROP ( wapplied<a> -- ) drop" CHECK-QUIET-CANDIDATE! -1 T=
: WAPDROP-D ( wapplied<a> -- ) drop ;
s" WAPDROP-W ( wapplied<wleaf> -- ) WAPDROP-D" CHECK-QUIET-CANDIDATE! 0 T=
\ record-at rejects a widened application: wapplied<wleaf> is 4 cells over 3
\ committed slots. An accessor rejects a family argument at any width, so only
\ record-at reaches the width condition.
s" WAPAT ( ^wapplied<wleaf> n -- ^wapplied<wleaf> ) record-at" CHECK-QUIET-CANDIDATE! 0 T=
s" WAPAT1 ( ^wapplied<n> n -- ^wapplied<n> ) record-at" CHECK-QUIET-CANDIDATE! -1 T=
\ record-at takes an instance of its family's storage size whatever its field
\ offsets: wpr<u32> lays b at 4, not 8, in 16 bytes; wbx<u32> takes only 8.
s" STRUCTURE wpr<t> DERIVE addr FIELD a t FIELD b u32 FIELD c u32 ;STRUCTURE" TCE-CATCH 0 T=
s" STRUCTURE wbx<t> DERIVE addr FIELD a t FIELD b t ;STRUCTURE" TCE-CATCH 0 T=
s" WPRAT ( ^wpr<u32> n -- ^wpr<u32> ) record-at" CHECK-QUIET-CANDIDATE! -1 T=
REJECTION:CAPTURE  s" : WBXAT ( ^wbx<u32> n -- ^wbx<u32> ) record-at ;" TCE-CATCH 70 T=
REJECTION:BUFFER$ s" error[E-RECORD-AT-LAYOUT]" STR:CONTAINS? TTRUE
REJECTION:BUFFER-OFF
\ A generic record-at leaves wbx's argument one cell, so a caller that binds it
\ wider or narrower is rejected at the call.
: WBXG ( ^wbx<a> n -- ^wbx<a> ) record-at ;
s" WBXG2 ( ^wbx<wleaf> n -- ^wbx<wleaf> ) WBXG" CHECK-QUIET-CANDIDATE! 0 T=
s" WBXG8 ( ^wbx<u8> n -- ^wbx<u8> ) WBXG" CHECK-QUIET-CANDIDATE! 0 T=
s" WBXGN ( ^wbx<n> n -- ^wbx<n> ) WBXG" CHECK-QUIET-CANDIDATE! -1 T=
\ An applied argument whose width is still open leaves wbx's size open: record-at
\ rejects it where written.
s" STRUCTURE wone<a> FIELD v a ;STRUCTURE" TCE-CATCH 0 T=
s" WBXP ( ^wbx<wone<b>> n -- ^wbx<wone<b>> ) record-at" CHECK-QUIET-CANDIDATE! 0 T=
\ A generic record-at or AT holds an argument to the fewest bytes that keep the
\ size: wkp, wpr, wz 16 from u8 up; zth 24 from u32 up; wbx 8 below a cell.
s" STRUCTURE wkp<t> DERIVE addr FIELD p n FIELD a t ;STRUCTURE" TCE-CATCH 0 T=
s" STRUCTURE wz<t> DERIVE addr FIELD a t FIELD b n ;STRUCTURE" TCE-CATCH 0 T=
s" STRUCTURE zth<t> DERIVE addr FIELD p n FIELD a t FIELD b u16 FIELD c u16 FIELD d u16 ;STRUCTURE" TCE-CATCH 0 T=
: WKPG ( ^wkp<a> n -- ^wkp<a> ) record-at ;
: WKPA ( ^wkp<a> n -- ^wkp<a> ) WKP:AT ;
: WPRG ( ^wpr<a> n -- ^wpr<a> ) record-at ;
: WPRA ( ^wpr<a> n -- ^wpr<a> ) WPR:AT ;
: WZG ( ^wz<a> n -- ^wz<a> ) record-at ;
: WZA ( ^wz<a> n -- ^wz<a> ) WZ:AT ;
: ZTHG ( ^zth<a> n -- ^zth<a> ) record-at ;
: ZTHA ( ^zth<a> n -- ^zth<a> ) ZTH:AT ;
: WBXA ( ^wbx<a> n -- ^wbx<a> ) WBX:AT ;
s" WKPG4 ( ^wkp<u32> n -- ^wkp<u32> ) WKPG" CHECK-QUIET-CANDIDATE! -1 T=
s" WKPA4 ( ^wkp<u32> n -- ^wkp<u32> ) WKPA" CHECK-QUIET-CANDIDATE! -1 T=
s" WPRG4 ( ^wpr<u32> n -- ^wpr<u32> ) WPRG" CHECK-QUIET-CANDIDATE! -1 T=
s" WPRA4 ( ^wpr<u32> n -- ^wpr<u32> ) WPRA" CHECK-QUIET-CANDIDATE! -1 T=
s" WZG1 ( ^wz<u8> n -- ^wz<u8> ) WZG" CHECK-QUIET-CANDIDATE! -1 T=
s" WZA1 ( ^wz<u8> n -- ^wz<u8> ) WZA" CHECK-QUIET-CANDIDATE! -1 T=
s" ZTHG4 ( ^zth<u32> n -- ^zth<u32> ) ZTHG" CHECK-QUIET-CANDIDATE! -1 T=
s" ZTHA4 ( ^zth<u32> n -- ^zth<u32> ) ZTHA" CHECK-QUIET-CANDIDATE! -1 T=
s" ZTHG2 ( ^zth<u16> n -- ^zth<u16> ) ZTHG" CHECK-QUIET-CANDIDATE! 0 T=
s" ZTHA2 ( ^zth<u16> n -- ^zth<u16> ) ZTHA" CHECK-QUIET-CANDIDATE! 0 T=
s" WBXA4 ( ^wbx<u32> n -- ^wbx<u32> ) WBXA" CHECK-QUIET-CANDIDATE! 0 T=
\ zpp is 16 bytes unless both arguments are narrow: a is measured with b at
\ u8 and holds a cell, b with a a cell and takes any size.
s" STRUCTURE zpp<a,b> DERIVE addr FIELD x a FIELD y b ;STRUCTURE" TCE-CATCH 0 T=
: ZPPG ( ^zpp<a,b> n -- ^zpp<a,b> ) record-at ;
: ZPPA ( ^zpp<a,b> n -- ^zpp<a,b> ) ZPP:AT ;
s" ZPPG81 ( ^zpp<n,u8> n -- ^zpp<n,u8> ) ZPPG" CHECK-QUIET-CANDIDATE! -1 T=
s" ZPPA81 ( ^zpp<n,u8> n -- ^zpp<n,u8> ) ZPPA" CHECK-QUIET-CANDIDATE! -1 T=
s" ZPPG41 ( ^zpp<u32,u8> n -- ^zpp<u32,u8> ) ZPPG" CHECK-QUIET-CANDIDATE! 0 T=
s" ZPPA41 ( ^zpp<u32,u8> n -- ^zpp<u32,u8> ) ZPPA" CHECK-QUIET-CANDIDATE! 0 T=
\ On a receiver with a at u32, AT holds the open b: zpp keeps its 16 bytes only
\ where b is a cell.
s" : ZPPAU ( ^zpp<u32,b> n -- ^zpp<u32,b> ) ZPP:AT ;" TCE-CATCH 0 T=
s" ZPPAU8 ( ^zpp<u32,n> n -- ^zpp<u32,n> ) ZPPAU" CHECK-QUIET-CANDIDATE! -1 T=
s" ZPPAU4 ( ^zpp<u32,u32> n -- ^zpp<u32,u32> ) ZPPAU" CHECK-QUIET-CANDIDATE! 0 T=
\ A field accessor on such a receiver: with a at u32, z stays at its declared
\ offset 16 only where b is a cell.
s" STRUCTURE zpq<a,b> DERIVE addr FIELD x a FIELD y b FIELD z n ;STRUCTURE" TCE-CATCH 0 T=
s" : ZPQZU ( ^zpq<u32,b> -- ^n ) ZPQ:Z ;" TCE-CATCH 0 T=
s" ZPQZU8 ( ^zpq<u32,n> -- ^n ) ZPQZU" CHECK-QUIET-CANDIDATE! -1 T=
s" ZPQZU4 ( ^zpq<u32,u32> -- ^n ) ZPQZU" CHECK-QUIET-CANDIDATE! 0 T=
\ zq is 24 bytes with z at 16, and no b keeps either beside a at u8.
s" STRUCTURE zq<a,b> DERIVE addr FIELD x a FIELD y a FIELD z b ;STRUCTURE" TCE-CATCH 0 T=
s" ZQZ8 ( ^zq<u8,b> -- ^b ) ZQ:Z" CHECK-QUIET-CANDIDATE! 0 T=
s" ZQAT8 ( ^zq<u8,b> n -- ^zq<u8,b> ) ZQ:AT" CHECK-QUIET-CANDIDATE! 0 T=
\ zsb is 24 bytes from u16 up and 16 at u8; zfz keeps z at 16 from u32 up.
s" STRUCTURE zsb<t> DERIVE addr FIELD p n FIELD a t FIELD b u8 FIELD c u8 FIELD d u8 FIELD e u8 FIELD f u8 FIELD g u8 FIELD h u8 ;STRUCTURE" TCE-CATCH 0 T=
: ZSBG ( ^zsb<a> n -- ^zsb<a> ) record-at ;
s" ZSBG2 ( ^zsb<u16> n -- ^zsb<u16> ) ZSBG" CHECK-QUIET-CANDIDATE! -1 T=
s" ZSBG1 ( ^zsb<u8> n -- ^zsb<u8> ) ZSBG" CHECK-QUIET-CANDIDATE! 0 T=
s" STRUCTURE zfz<t> DERIVE addr FIELD a t FIELD b u16 FIELD c u16 FIELD d u16 FIELD z n ;STRUCTURE" TCE-CATCH 0 T=
: ZFZZ ( ^zfz<t> -- ^n ) ZFZ:Z ;
s" ZFZZ4 ( ^zfz<u32> -- ^n ) ZFZZ" CHECK-QUIET-CANDIDATE! -1 T=
s" ZFZZ2 ( ^zfz<u16> -- ^n ) ZFZZ" CHECK-QUIET-CANDIDATE! 0 T=
\ A quotation's receiver is open, so AT's published effect holds zth's a to 4 bytes.
s" ZTHQ2 ( ^zth<u16> n -- ^zth<u16> ) [: ZTH:AT ;] execute" CHECK-QUIET-CANDIDATE! 0 T=
s" ZTHQ4 ( ^zth<u32> n -- ^zth<u32> ) [: ZTH:AT ;] execute" CHECK-QUIET-CANDIDATE! -1 T=
\ A sum steps by its width in cells, so a u8 payload steps as one cell does.
: WOPG ( ^wopt<a> n -- ^wopt<a> ) record-at ;
s" WOPG8 ( ^wopt<u8> n -- ^wopt<u8> ) WOPG" CHECK-QUIET-CANDIDATE! -1 T=
s" WOPG2 ( ^wopt<wleaf> n -- ^wopt<wleaf> ) WOPG" CHECK-QUIET-CANDIDATE! 0 T=
\ UNMAKE's empty body must give back exactly the bundle's cells: wapplied<wleaf>
\ is 4 cells and its fields wholder<wleaf> n are 4.
s" WAPUN ( wapplied<wleaf> -- wholder<wleaf> n ) WAPPLIED:UNMAKE" CHECK-QUIET-CANDIDATE! -1 T=
s" WAPUNFLAT ( wapplied<wleaf> -- wleaf n n ) WAPPLIED:UNMAKE" CHECK-QUIET-CANDIDATE! 0 T=

TYPED-VARIABLE WNST-V wnst
TYPED-VARIABLE WAP-V wapplied<wleaf>
TYPED-VARIABLE WAPN-V wapplied<n>
package NESTED-WIDTH-RT
: WNST-OPT ( -- wopt<wres<n,n>> ) 5 WRES:OK WOPT:SOME ;
: WNST-MK ( -- wnst ) WNST-OPT WNST:NESTED ;
: WNST-GET ( wnst -- n ) MATCH wnst nested OF MATCH wopt some OF MATCH wres ok OF ENDOF err OF ENDOF ;MATCH ENDOF none OF 0 ENDOF ;MATCH ENDOF nop OF -1 ENDOF ;MATCH ;
: WAPN-READ ( -- n n n )                    \ item, nested stamp, stamp
   WAPN-V @ WAPPLIED:UNMAKE {: stamp:n :}
   WHOLDER:UNMAKE stamp ;
: WHOLD-MK ( wleaf n -- wholder<wleaf> ) WHOLDER:MAKE ;
: WAP-MK ( wholder<wleaf> n -- wapplied<wleaf> ) WAPPLIED:MAKE ;
: WAP-READ ( -- n n n n )                   \ left, right, nested stamp, stamp
   WAP-V @ WAPPLIED:UNMAKE {: stamp:n :}
   WHOLDER:UNMAKE {: nstamp:n :}
   WLEAF:UNMAKE nstamp stamp ;
public
: RUN ( -- )
   5551
   depth WNST-MK WNST-V ! depth swap - 1 T=      \ the store consumes exactly the 4 cells NESTED pushed (base: 3 of 4)
   WNST-V @ WNST-GET 5 T=
   depth WNST:NOP WNST-V ! depth swap - 1 T=     \ NOP's 3 pads + tag are the same 4 cells
   WNST-V @ WNST-GET -1 T=
   depth 6 7 WHOLDER:MAKE 8 WAPPLIED:MAKE WAPN-V ! depth swap - 1 T=   \ wapplied<n> is 3 cells: wholder<n>'s 2 and the stamp
   WAPN-READ 8 T= 7 T= 6 T=
   depth 1 2 WLEAF:MAKE 3 WHOLD-MK 4 WAP-MK WAP-V ! depth swap - 1 T=
   WAP-READ 4 T= 3 T= 2 T= 1 T=
   5551 T= ;
;package
NESTED-WIDTH-RT:RUN
s" NESTED-APP-WIDTH" type cr

\ A parametric family application and a single-effect quotation as variant
\ payloads construct and MATCH; the quotation payload is one xt cell recovered
\ in the arm.
SUMTYPE pqinn<a> VARIANT yes a ;VARIANT VARIANT no ;VARIANT ;SUMTYPE
SUMTYPE pqhold VARIANT hh pqinn<n> ;VARIANT ;SUMTYPE
: PQ-MK ( n -- pqhold ) PQINN:YES PQHOLD:HH ;
: PQ-GET ( pqhold -- n ) MATCH pqhold hh OF MATCH pqinn yes OF ENDOF no OF 0 ENDOF ;MATCH ENDOF ;MATCH ;
: PQ-RT ( -- n ) 7 PQ-MK PQ-GET ;
PQ-RT 7 T=
SUMTYPE pqact VARIANT run [ n -- n ] ;VARIANT VARIANT nop ;VARIANT ;SUMTYPE
: PQ-APP ( pqact -- n ) MATCH pqact run OF 5 swap execute ENDOF nop OF 0 ENDOF ;MATCH ;
: PQ-RUN ( -- n ) [: 1 + ;] PQACT:RUN PQ-APP ;
PQ-RUN 6 T=
s" : PQ-BADQ ( -- pqact ) [: 0 0= ;] PQACT:RUN ;" TCE-CATCH 70 T=

SUMTYPE pq2 VARIANT run [ n n -- n ] ;VARIANT VARIANT nop ;VARIANT ;SUMTYPE
: PQ2-APP ( pq2 -- n ) MATCH pq2 run OF 3 4 rot execute ENDOF nop OF 0 ENDOF ;MATCH ;
: PQ2-RUN ( -- n ) [: + ;] PQ2:RUN PQ2-APP ;
PQ2-RUN 7 T=
s" : PQ2-BADQ ( -- pq2 ) [: 1 + ;] PQ2:RUN ;" TCE-CATCH 70 T=
SUMTYPE pq0 VARIANT run [ -- n ] ;VARIANT VARIANT nop ;VARIANT ;SUMTYPE
: PQ0-APP ( pq0 -- n ) MATCH pq0 run OF execute ENDOF nop OF 0 ENDOF ;MATCH ;
: PQ0-RUN ( -- n ) [: 9 ;] PQ0:RUN PQ0-APP ;
PQ0-RUN 9 T=
variable PQD-SINK
SUMTYPE pqd VARIANT run [ n -- ] ;VARIANT VARIANT nop ;VARIANT ;SUMTYPE
: PQD-APP ( pqd -- n ) MATCH pqd run OF 5 swap execute PQD-SINK @ ENDOF nop OF 0 ENDOF ;MATCH ;
: PQD-RUN ( -- n ) 0 PQD-SINK ! [: PQD-SINK ! ;] PQD:RUN PQD-APP ;
PQD-RUN 5 T=
create PQM-BUF 4 allot  3 PQM-BUF c!
SUMTYPE pqm VARIANT run [ n ^u8 -- n ] ;VARIANT VARIANT nop ;VARIANT ;SUMTYPE
: PQM-APP ( pqm -- n ) MATCH pqm run OF 5 PQM-BUF 100 >r rot execute r> + ENDOF nop OF 0 ENDOF ;MATCH ;
: PQM-RUN ( -- n ) [: drop ;] PQM:RUN PQM-APP ;
PQM-RUN 105 T=
s" PARAMETRIC-QUOT-PAYLOAD" type cr

\ A constructor effect may ground a generic payload/result parameter from a
\ closed one-cell nominal family. The binding happens while equal-family result
\ arguments pair, before the same variable meets the constructor payload.
package zpub
public

ENUM rfbtag red blue ;ENUM
ENUM rfberr bad worse ;ENUM
STRUCTURE rfbprod FIELD value n ;STRUCTURE
NEWTYPE rfbcell<a>
NEWTYPE rfbpair<a,b>
STRUCTURE rfbwone<a> FIELD value a ;STRUCTURE

\ Each constructor arm grounds its own parameter. The conditional forces the
\ independently checked arms through one joined result, then MATCH proves the
\ exact runtime tag and payload survive.
: RFB-OK  ( rfbtag -- result<rfbtag,rfberr> ) RESULT:OK ;
: RFB-ERR ( rfberr -- result<rfbtag,rfberr> ) RESULT:ERR ;
: RFB-SELECT ( bool -- result<rfbtag,rfberr> )
   if ZPUB-RFBTAG:RED RESULT:OK else ZPUB-RFBERR:BAD RESULT:ERR then ;
: RFB-TAG# ( rfbtag -- n )
   MATCH rfbtag red OF 11 ENDOF blue OF 12 ENDOF ;MATCH ;
: RFB-ERR# ( rfberr -- n )
   MATCH rfberr bad OF 21 ENDOF worse OF 22 ENDOF ;MATCH ;
: RFB-VALUE ( result<rfbtag,rfberr> -- n )
   MATCH result ok OF RFB-TAG# ENDOF err OF RFB-ERR# ENDOF ;MATCH ;

\ Fresh generated-constructor paths exercise the same bidirectional seeding
\ independently of the shared RESULT provider, with width-1 enum and product
\ layout arguments.
: RFB-ZENUM ( rfbtag -- zpoly<rfbtag,rfberr> ) ZPOLY:OK ;
: RFB-ZPROD ( rfbprod -- zpoly<rfbprod,rfberr> ) ZPOLY:OK ;
: RFB-ZENUM# ( zpoly<rfbtag,rfberr> -- n )
   MATCH zpoly ok OF RFB-TAG# ENDOF err OF RFB-ERR# ENDOF ;MATCH ;
: RFB-ZPROD# ( zpoly<rfbprod,rfberr> -- n )
   MATCH zpoly ok OF ZPUB-RFBPROD:UNMAKE ENDOF err OF RFB-ERR# ENDOF ;MATCH ;
: RFB-PROD-OK ( rfbprod -- result<rfbprod,rfberr> ) RESULT:OK ;
: RFB-PROD# ( result<rfbprod,rfberr> -- n )
   MATCH result ok OF ZPUB-RFBPROD:UNMAKE ENDOF err OF RFB-ERR# ENDOF ;MATCH ;
: RFB-RUN ( -- )
   ZPUB-RFBTAG:BLUE RFB-OK RFB-VALUE 12 T=
   ZPUB-RFBERR:WORSE RFB-ERR RFB-VALUE 22 T=
   0 0= RFB-SELECT RFB-VALUE 11 T=
   0 0= 0= RFB-SELECT RFB-VALUE 21 T=
   ZPUB-RFBTAG:BLUE RFB-ZENUM RFB-ZENUM# 12 T=
   29 ZPUB-RFBPROD:MAKE RFB-ZPROD RFB-ZPROD# 29 T=
   31 ZPUB-RFBPROD:MAKE RFB-PROD-OK RFB-PROD# 31 T= ;
RFB-RUN

\ A generic same-family identity supplies the reverse argument orientation.
\ Repeating one parameter propagates its first grounding; a different second
\ grounding and a later inconsistent top-level use both reject.
: RFB-ALIAS ( rfbpair<a,a> -- rfbpair<a,a> ) ;
: RFB-LATER ( a rfbpair<a,b> -- a ) drop ;
s" RFB-A1 ( rfbpair<rfbtag,rfbtag> -- rfbpair<rfbtag,rfbtag> ) RFB-ALIAS"
   CHECK-QUIET-CANDIDATE! -1 T=
s" RFB-A2 ( rfbpair<rfbtag,rfberr> -- rfbpair<rfbtag,rfberr> ) RFB-ALIAS"
   CHECK-QUIET-CANDIDATE! 0 T=
s" RFB-L1 ( rfbtag rfbpair<rfbtag,rfberr> -- rfbtag ) RFB-LATER"
   CHECK-QUIET-CANDIDATE! -1 T=
s" RFB-L2 ( rfberr rfbpair<rfbtag,rfberr> -- rfberr ) RFB-LATER"
   CHECK-QUIET-CANDIDATE! 0 T=

\ The alias variable occurs only in stored positions, so it takes a two-cell
\ term and a term behind a pointer.
: RFB-PTR-ID ( ^rfbpair<a,a> -- ^rfbpair<a,a> ) ;
s" RFB-WIDE ( rfbpair<clw2,clw2> -- rfbpair<clw2,clw2> ) RFB-ALIAS"
   CHECK-QUIET-CANDIDATE! -1 T=
s" RFB-PTR ( ^rfbpair<rfbtag,rfbtag> -- ^rfbpair<rfbtag,rfbtag> ) RFB-PTR-ID"
   CHECK-QUIET-CANDIDATE! -1 T=

\ An open family term grounds the alias variable, its own variable taking
\ only what memory holds; a one-cell family holding a linear resource cannot.
\ Nominal family and payload roles stay exact, including after logical values
\ lower to hidden physical fields.
s" RFB-OPEN ( rfbpair<clopt<a>,clopt<a>> -- rfbpair<clopt<a>,clopt<a>> ) RFB-ALIAS"
   CHECK-QUIET-CANDIDATE! -1 T=
s" RFB-LIN ( rfbpair<rfbcell<own>,rfbcell<own>> -- rfbpair<rfbcell<own>,rfbcell<own>> ) RFB-ALIAS"
   CHECK-QUIET-CANDIDATE! 0 T=
s" RFB-XFAM ( rfbtag -- clopt<rfbtag> ) RESULT:OK"
   CHECK-QUIET-CANDIDATE! 0 T=
s" RFB-XPAY ( rfberr -- result<rfbtag,rfberr> ) RESULT:OK"
   CHECK-QUIET-CANDIDATE! 0 T=

\ RESULT:OK leaves err's argument open: a drop leaves it so, and an output that
\ decides it linear rejects a copy made before.
TYPED-VARIABLE RFB-OV option<rfbtag>
TYPED-VARIABLE RFB-ON option<n>
s" RFB-SOME-DROP ( rfbtag -- ) OPTION:SOME drop" CHECK-QUIET-CANDIDATE! -1 T=
REJECTION:CAPTURE
s" RFB-SOME-WRONG ( rfbtag -- ) OPTION:SOME RFB-ON !" CHECK-CANDIDATE! 0 T=
REJECTION:BUFFER$ s" found: option<rfbtag>" STR:CONTAINS? TTRUE
REJECTION:BUFFER-OFF
s" RFB-OK-FREE ( rfbtag -- ) RESULT:OK drop" CHECK-QUIET-CANDIDATE! -1 T=
s" RFB-OK-LIN ( rfbtag -- result<rfbtag,zplin> result<rfbtag,zplin> ) RESULT:OK dup"
   CHECK-QUIET-CANDIDATE! 0 T=
: RFB-REST# ( option<rfbtag> -- n ) MATCH option some OF RFB-TAG# ENDOF none OF 0 ENDOF ;MATCH ;
: RFB-SOME-RUN ( -- )
   ZPUB-RFBTAG:BLUE OPTION:SOME RFB-OV !
   RFB-OV @ RFB-REST# 12 T= ;
RFB-SOME-RUN
\ A payload below an open option seeds the constructor: MAKE needs no declared output.
STRUCTURE rfbslot<a> FIELD head a FIELD rest option<a> ;STRUCTURE
: RFB-SLOT-RUN ( -- )
   5551 ZPUB-RFBTAG:BLUE OPTION:NONE ZPUB-RFBSLOT:MAKE ZPUB-RFBSLOT:UNMAKE
   RFB-REST# 0 T= RFB-TAG# 12 T= 5551 T=
   5551 ZPUB-RFBTAG:RED ZPUB-RFBTAG:BLUE OPTION:SOME ZPUB-RFBSLOT:MAKE ZPUB-RFBSLOT:UNMAKE
   RFB-REST# 12 T= RFB-TAG# 11 T= 5551 T= ;
RFB-SLOT-RUN
s" RESULT-FAMILY-BIND" type cr

;package

\ Reserved construct resolves in its owner's global package. The dynamically
\ evaluated definitions are real checked compiles.
s" : RFB-CON-E ( zpub:rfbtag -- result<zpub:rfbtag,zpub:rfberr> ) construct result ok ;"
   TCE-CATCH 0 T=
s" : RFB-CON-P ( zpub:rfbprod -- result<zpub:rfbprod,zpub:rfberr> ) construct result ok ;"
   TCE-CATCH 0 T=
s" : RFB-CON-RUN ( -- ) ZPUB-RFBTAG:RED RFB-CON-E ZPUB:RFB-VALUE 11 T= 37 ZPUB-RFBPROD:MAKE RFB-CON-P ZPUB:RFB-PROD# 37 T= ;"
   TCE-CATCH 0 T=
RFB-CON-RUN
\ An open variable below a pointer leaves the payload's width decided,
\ so either constructor seeds RESULT's payload with rfbwone<^a>.
s" : RFB-PTR-GEN ( zpub:rfbwone<^a> -- result<zpub:rfbwone<^a>,n> ) RESULT:OK ;"
   TCE-CATCH 0 T=
s" : RFB-PTR-CON ( zpub:rfbwone<^a> -- result<zpub:rfbwone<^a>,n> ) construct result ok ;"
   TCE-CATCH 0 T=
TYPED-VARIABLE RFB-CELL n
: RFB-PTR@ ( result<zpub:rfbwone<^n>,n> -- n )
   MATCH result ok OF ZPUB-RFBWONE:UNMAKE @ ENDOF err OF drop 0 ENDOF ;MATCH ;
s" : RFB-PTR-RUN ( -- ) 77 RFB-CELL ! RFB-CELL ZPUB-RFBWONE:MAKE RFB-PTR-GEN RFB-PTR@ 77 T= RFB-CELL ZPUB-RFBWONE:MAKE RFB-PTR-CON RFB-PTR@ 77 T= ;"
   TCE-CATCH 0 T=
RFB-PTR-RUN

\ A sum one variant puts an address in and another a number, in the same cell,
\ is rejected as stored: the build could not tell which the cell holds.
SUMTYPE zaddrmix VARIANT ref ^n ;VARIANT VARIANT num n ;VARIANT ;SUMTYPE
REJECTION:CAPTURE  s" 1 TYPED-BUFFER ZAM-BUF zaddrmix" TCE-CATCH 70 T=
REJECTION:BUFFER$ s" error[E-BAD-STORAGE]" STR:CONTAINS? TTRUE
REJECTION:BUFFER-OFF

\ A sum's tag, its last cell, and an enum are numbers, so one in another
\ variant's address cell is rejected the same.
SUMTYPE zn VARIANT inner option<n> ;VARIANT VARIANT pair n ^n ;VARIANT ;SUMTYPE
REJECTION:CAPTURE  s" 1 TYPED-BUFFER ZN-BUF zn" TCE-CATCH 70 T=
REJECTION:BUFFER$ s" in cell 1 of an element" STR:CONTAINS? TTRUE
REJECTION:BUFFER-OFF
ENUM zhue red green blue ;ENUM
SUMTYPE zc VARIANT ref ^n ;VARIANT VARIANT tint zhue ;VARIANT ;SUMTYPE
REJECTION:CAPTURE  s" 1 TYPED-BUFFER ZC-BUF zc" TCE-CATCH 70 T=
REJECTION:BUFFER$ s" error[E-BAD-STORAGE]" STR:CONTAINS? TTRUE
REJECTION:BUFFER-OFF

\ Every cell of a byte buffer is a number, not only its first.
STRUCTURE zbb BUFFER bytes 16 ;STRUCTURE
SUMTYPE zb VARIANT blob zbb ;VARIANT VARIANT pair n ^n ;VARIANT ;SUMTYPE
REJECTION:CAPTURE  s" 1 TYPED-BUFFER ZB-BUF zb" TCE-CATCH 70 T=
REJECTION:BUFFER$ s" error[E-BAD-STORAGE]" STR:CONTAINS? TTRUE
REJECTION:BUFFER-OFF

\ A constructor's payload on the stack decides the arguments it carries, whatever
\ the declared output says; the declared output decides only the others.
ENUM zsflag up down ;ENUM
ENUM zsbox<a> VARIANT full FIELD v a ;VARIANT VARIANT empty ;VARIANT ;ENUM
s" : ZS-X ( -- option<zsflag> ) 3 OPTION:SOME drop construct zsflag up OPTION:SOME ;" TCE-CATCH 0 T=
s" : ZS-Y ( -- result<n,n> result<zsflag,n> ) 7 RESULT:OK construct zsflag up RESULT:OK ;" TCE-CATCH 0 T=
s" : ZS-Z ( -- option<n> option<zsflag> ) 3 OPTION:SOME construct zsflag up OPTION:SOME ;" TCE-CATCH 0 T=
s" : ZS-B ( -- zsbox<zsflag> ) 3 ZSBOX:FULL drop construct zsflag up ZSBOX:FULL ;" TCE-CATCH 0 T=

T-REPORT

;using
