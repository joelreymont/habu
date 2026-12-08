\ package-names-test.f - a package's names are one set across its private,
\ public and global sections: a second definition of a name is rejected at the
\ second, whichever section came first, and every neighbouring shape that is
\ not two definitions in one package stays legal.

require src/lib/prelude.f
require src/lib/error.f
require src/lib/string.f
require src/lib/test/assert.f
require src/lib/test/eval.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/process.f
require src/lib/process-command.f
require src/lib/engine-candidate.f
require src/lib/time.f

\ The cases stay at top level: each opens a package in the evaluated source.
package PACKAGE-NAMES
private

T-RESET

TYPED-VARIABLE PNE-A ^u8   variable PNE-U
: PNE-GO ( -- )  PNE-A @ PNE-U @ >str evaluate-closed ;

PATH-CAP BUFFER: DIR   variable DIR-U
PATH-CAP BUFFER: FILE  variable FILE-U
: DIR$ ( -- str )  DIR DIR-U @ >str ;
: FILE$ ( -- str )  FILE FILE-U @ >str ;

: FILE! ( str -- )  {: text:str :}
   s" habu-package-names" FS:MKTEMP-DIR {: d:str :}
   d STR:DATA DIR d STR:LEN BYTE-COPY  d STR:LEN DIR-U !
   DIR$ s" main.f" FILE FS:JOIN-PATH FILE-U !
   FILE$ text FS:WRITE-ALL ;

: ERR-HAS ( CMD:command str -- CMD:command )  {: want:str :}
   CMD:ERR$ want STR:CONTAINS? TTRUE ;

: REJECTED ( CMD:command str str str -- CMD:command )  {: head:str at:str label:str :}
   ENGINE-CANDIDATE:PATH$ TIME:FOREVER CMD:RUN-OUTCOME
   PROCESS:ENDING>RC RC>N EXIT-STATUS:REJECTED T=
   head ERR-HAS  at ERR-HAS  label ERR-HAS ;

: LOAD ( CMD:command -- CMD:command )
   CMD:RESET  s" --load" CMD:ARG+  FILE$ CMD:ARG+ ;

: VERIFY ( CMD:command -- CMD:command )
   CMD:RESET  s" --load" CMD:ARG+  s" tools/check.f" CMD:ARG+
   s" --" CMD:ARG+  s" --verify-only" CMD:ARG+  FILE$ CMD:ARG+ ;

public

\ A load and a check of the file main.f holding TEXT are both rejected with the
\ record's first line HEAD, its place AT and its LABEL.
: BOTH-REJECTED ( str str str str -- )  {: text:str head:str at:str label:str :}
   text FILE!
   [: [: LOAD head at label REJECTED  VERIFY head at label REJECTED ;] CMD:WITH-COMMAND ;]
   [: DIR$ FS:REMOVE-TREE ;] finally ;

\ The source's throw code, 0 when accepted: it comes from the string that
\ carried the second definition.
: PNE-CATCH ( str -- n )  dup STR:LEN PNE-U ! STR:DATA PNE-A !  [: PNE-GO ;] catch ;

\ The captured rejection record contains the text.
: SAID ( str -- )  {: s:str :}  REJECTION:BUFFER$ s STR:CONTAINS? TTRUE ;

;package

\ === rejected: two definitions of one name in one package =====================
\ A private word, then a public one.
REJECTION:CAPTURE
s\" package PNT-A\n: F ( -- n ) 1 ;\npublic\n: F ( -- n ) 2 ;\n;package"
   PACKAGE-NAMES:PNE-CATCH 70 T=
s" error[E-DUPLICATE-DEFINITION]: `F` is already defined in this package's private section"
   PACKAGE-NAMES:SAID
s" = evaluated: : F ( -- n ) 2 ;" PACKAGE-NAMES:SAID  REJECTION:BUFFER-OFF

\ A public word, then a private one.
REJECTION:CAPTURE
s\" package PNT-B\npublic\n: G ( -- n ) 1 ;\nprivate\n: G ( -- n ) 2 ;\n;package"
   PACKAGE-NAMES:PNE-CATCH 70 T=
s" error[E-DUPLICATE-DEFINITION]: `G` is already defined in this package's public section"
   PACKAGE-NAMES:SAID
s" = evaluated: : G ( -- n ) 2 ;" PACKAGE-NAMES:SAID  REJECTION:BUFFER-OFF

\ A storage word against a colon word.
REJECTION:CAPTURE
s\" package PNT-C\nvariable V\npublic\n: V ( -- n ) 1 ;\n;package"
   PACKAGE-NAMES:PNE-CATCH 70 T=
s" error[E-DUPLICATE-DEFINITION]: `V` is already defined in this package's private section"
   PACKAGE-NAMES:SAID
s" = evaluated: : V ( -- n ) 1 ;" PACKAGE-NAMES:SAID  REJECTION:BUFFER-OFF

\ A private word, then one in the package's `global` section: the global word's
\ bare name would bind the private one.
REJECTION:CAPTURE
s\" package PNT-D\n: PNT-R ( -- n ) 1 ;\nglobal\n: PNT-R ( -- n ) 2 ;\n;package"
   PACKAGE-NAMES:PNE-CATCH 70 T=
s" error[E-DUPLICATE-DEFINITION]: `PNT-R` is already defined in this package's private section"
   PACKAGE-NAMES:SAID
s" = evaluated: : PNT-R ( -- n ) 2 ;" PACKAGE-NAMES:SAID  REJECTION:BUFFER-OFF

\ A public word, then one in the package's `global` section.
REJECTION:CAPTURE
s\" package PNT-L\npublic\n: PNT-T ( -- n ) 1 ;\nglobal\n: PNT-T ( -- n ) 2 ;\n;package"
   PACKAGE-NAMES:PNE-CATCH 70 T=
s" error[E-DUPLICATE-DEFINITION]: `PNT-T` is already defined in this package's public section"
   PACKAGE-NAMES:SAID
s" = evaluated: : PNT-T ( -- n ) 2 ;" PACKAGE-NAMES:SAID  REJECTION:BUFFER-OFF

\ A private word, then a public one in a reopened block of the package.
REJECTION:CAPTURE
s\" package PNT-M\n: P ( -- n ) 1 ;\n;package\npackage PNT-M\npublic\n: P ( -- n ) 2 ;\n;package"
   PACKAGE-NAMES:PNE-CATCH 70 T=
s" error[E-DUPLICATE-DEFINITION]: `P` is already defined in this package's private section"
   PACKAGE-NAMES:SAID
s" = evaluated: : P ( -- n ) 2 ;" PACKAGE-NAMES:SAID  REJECTION:BUFFER-OFF

\ `EXPORT` of another package's word under a tail the package holds.
REJECTION:CAPTURE
s\" package PNT-K0\npublic\n: Q ( -- n ) 1 ;\n;package\npackage PNT-K\n: Q ( -- n ) 2 ;\npublic\nEXPORT PNT-K0:Q\n;package"
   PACKAGE-NAMES:PNE-CATCH 70 T=
s" error[E-DUPLICATE-DEFINITION]: `Q` is already defined in this package's private section"
   PACKAGE-NAMES:SAID
s" = evaluated: EXPORT PNT-K0:Q" PACKAGE-NAMES:SAID  REJECTION:BUFFER-OFF

\ A private word of a public definer's clause name.
REJECTION:CAPTURE
s\" package PNT-O\n: MK;does ( -- n ) 5 ;\npublic\n: MK ( n -- ) create , does> ( -- n ) @ ;\n;package"
   PACKAGE-NAMES:PNE-CATCH 70 T=
s" error[E-DUPLICATE-DEFINITION]: `MK;does` is already defined in this package's private section"
   PACKAGE-NAMES:SAID
s" = evaluated: : MK ( n -- ) create , does> ( -- n ) @ ;" PACKAGE-NAMES:SAID  REJECTION:BUFFER-OFF

\ A type's generated word of a public word's name is the declaration's error.
s\" package PT\npublic\n: SHP-CIRC ( -- n ) 1 ;\nprivate\nSUMTYPE shp VARIANT circ n ;VARIANT ;SUMTYPE\n;package\n"
s" error[E-BAD-DECLARATION]: bad sumtype declaration `shp`"
s" main.f:5:9"
s" ^^^ generated declaration already defined in this package's public section"
   PACKAGE-NAMES:BOTH-REJECTED

\ So is a type's generated converter.
s\" package PT\npublic\n: >WIDG ( -- n ) 1 ;\nprivate\nDEFTYPE WIDG\n\n: LATER ( -- n ) 1 ;\n;package\n"
s" error[E-BAD-DECLARATION]: bad deftype declaration `widg`"
s" main.f:5:9"
s" ^^^^ generated declaration already defined in this package's public section"
   PACKAGE-NAMES:BOTH-REJECTED

\ A converter over a base, in the public section, of a private word's name.
s\" package PT\n: WIDG>STR ( -- n ) 1 ;\npublic\nDEFTYPE WIDG str\n;package\n"
s" error[E-BAD-DECLARATION]: bad deftype declaration `WIDG`"
s" main.f:4:9"
s" ^^^^ generated declaration already defined in this package's private section"
   PACKAGE-NAMES:BOTH-REJECTED

\ `EXPORT` of another package's definer beside a private word of its clause's name.
s\" package PQ\npublic\n: MK ( n -- ) create , does> ( -- n ) @ ;\n;package\npackage PX\n: MK;does ( -- n ) 1 ;\npublic\nEXPORT PQ:MK\n;package\n"
s" error[E-DUPLICATE-DEFINITION]: `MK;does` is already defined in this package's private section"
s" main.f:8:11"
s" ^^ already defined"
   PACKAGE-NAMES:BOTH-REJECTED

\ === accepted: shapes that are not two definitions in one package ============
\ A `global`-section word, then a private one: the package word shadows a global
\ word whose contract was read before it existed.
s\" package PNT-E\nglobal\n: PNT-S ( -- n ) 1 ;\nprivate\n: PNT-S ( -- n ) 2 ;\npublic\n: USE ( -- n ) PNT-S ;\n;package"
   PACKAGE-NAMES:PNE-CATCH 0 T=
s\" : PNT-E-CK ( -- ) PNT-S 1 <> PNT-E:USE 2 <> or if s\q global or private word lost\q 1 die then ;\nPNT-E-CK"
   PACKAGE-NAMES:PNE-CATCH 0 T=

\ The same tail in two packages.
s\" package PNT-F\npublic\n: H ( -- n ) 1 ;\n;package\npackage PNT-G\npublic\n: H ( -- n ) 2 ;\n;package"
   PACKAGE-NAMES:PNE-CATCH 0 T=
s\" : PNT-G-CK ( -- ) PNT-F:H 1 <> PNT-G:H 2 <> or if s\q a package lost its own H\q 1 die then ;\nPNT-G-CK"
   PACKAGE-NAMES:PNE-CATCH 0 T=

\ `EXPORT` of the package's own private word into public is that word, not a
\ second one.
s\" package PNT-H\n: K ( -- n ) 5 ;\npublic\nEXPORT PNT-H:K\n;package"
   PACKAGE-NAMES:PNE-CATCH 0 T=
s\" : PNT-H-CK ( -- ) PNT-H:K 5 <> if s\q the export is not the private word\q 1 die then ;\nPNT-H-CK"
   PACKAGE-NAMES:PNE-CATCH 0 T=

\ So is an export of that export into the package's `global` section.
s\" package PNT-P\n: PNT-V ( -- n ) 5 ;\npublic\nEXPORT PNT-V\nglobal\nEXPORT PNT-P:PNT-V\n;package"
   PACKAGE-NAMES:PNE-CATCH 0 T=
s\" : PNT-P-CK ( -- ) PNT-V 5 <> if s\q the global export is not the private word\q 1 die then ;\nPNT-P-CK"
   PACKAGE-NAMES:PNE-CATCH 0 T=

\ And one back from another package's export of it.
s\" package PNT-Q\n: W ( -- n ) 5 ;\n;package\npackage PNT-Q0\npublic\nEXPORT PNT-Q:W\n;package\npackage PNT-Q\npublic\nEXPORT PNT-Q0:W\n;package"
   PACKAGE-NAMES:PNE-CATCH 0 T=
s\" : PNT-Q-CK ( -- ) PNT-Q:W 5 <> if s\q the returned export is not the private word\q 1 die then ;\nPNT-Q-CK"
   PACKAGE-NAMES:PNE-CATCH 0 T=

\ Branches of opposite `[if]` conditions never load together.
s\" package PNT-I\nfalse [if]\n: M ( -- n ) 1 ;\n[then]\ntrue [if]\npublic\n: M ( -- n ) 2 ;\n[then]\n;package"
   PACKAGE-NAMES:PNE-CATCH 0 T=
s\" : PNT-I-CK ( -- ) PNT-I:M 2 <> if s\q the loaded branch lost its M\q 1 die then ;\nPNT-I-CK"
   PACKAGE-NAMES:PNE-CATCH 0 T=

\ `undefine` retires the private word, so the name may be defined again.
s\" package PNT-J\n: N ( -- n ) 1 ;\nundefine N\npublic\n: N ( -- n ) 2 ;\n;package"
   PACKAGE-NAMES:PNE-CATCH 0 T=
s\" : PNT-J-CK ( -- ) PNT-J:N 2 <> if s\q the redefinition lost its N\q 1 die then ;\nPNT-J-CK"
   PACKAGE-NAMES:PNE-CATCH 0 T=

\ `undefine` of a private word that shadows a global word lets the global bind
\ again.
s" : PNT-U ( -- n ) 7 ;" PACKAGE-NAMES:PNE-CATCH 0 T=
s\" package PNT-N\n: PNT-U ( -- n ) 1 ;\nundefine PNT-U\npublic\n: USE ( -- n ) PNT-U ;\n;package"
   PACKAGE-NAMES:PNE-CATCH 0 T=
s\" : PNT-N-CK ( -- ) PNT-N:USE 7 <> if s\q the retired private word bound its tail\q 1 die then ;\nPNT-N-CK"
   PACKAGE-NAMES:PNE-CATCH 0 T=

T-REPORT
