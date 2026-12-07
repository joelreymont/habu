\ load-graph.f - the load graph of the registry's tests: every file a test loads
\ and every file those load, each read once and named by its canonical path,
\ with the imports and launches it makes.

require src/lib/error.f
require src/lib/string.f
require src/lib/string-option.f
require src/lib/fs.f
require src/lib/test/suite.f
require tools/lint/text.f
require src/lib/source-lex.f
require test/load-refs.f
require src/habu/fnv.f

package LOAD-GRAPH

$2000 constant HASH-CAP                  \ slots, a power of two; half may fill

DYNAMIC-BUFFER PATH-BYTES u8
DYNAMIC-BUFFER PATH-OFF n
DYNAMIC-BUFFER PATH-LEN n
DYNAMIC-BUFFER EDGE-OFF n                \ its first edge
DYNAMIC-BUFFER EDGE-CNT n
DYNAMIC-BUFFER EDGES n                   \ each file's loads, back to back
DYNAMIC-BUFFER EDGE-LINE n               \ the line naming each load
DYNAMIC-BUFFER EDGE-IMPORT bool          \ TRUE for an import, FALSE for a launch
create HASH HASH-CAP cells allot         \ file id + 1 per slot; 0 is empty

variable PATH-U
variable FILE-N
variable EDGE-N
variable PROBE

: FILE$ ( n -- str ) {: id:n :}
   0 PATH-BYTES id PATH-OFF @ +
   id PATH-LEN @ >str ;

: FILE-ADD ( str -- n ) {: s:str :}
   FILE-N @ {: id:n :}
   PATH-U @ s STR:LEN + PATH-BYTES-RESERVE
   id 1+ PATH-OFF-RESERVE
   id 1+ PATH-LEN-RESERVE
   id 1+ EDGE-OFF-RESERVE
   id 1+ EDGE-CNT-RESERVE
   s STR:DATA 0 PATH-BYTES PATH-U @ + s STR:LEN BYTE-COPY
   PATH-U @ id PATH-OFF !
   s STR:LEN id PATH-LEN !
   0 id EDGE-OFF !
   0 id EDGE-CNT !
   PATH-U @ s STR:LEN + PATH-U !
   id 1+ FILE-N !
   id ;

: HASH-SLOT ( n -- ^n )
   cells HASH + ;

: SLOT-ID ( -- n )
   PROBE @ HASH-SLOT @ ;

\ Probe from a canonical path's hash to the slot holding it, or to the empty
\ slot it would take.
: PROBE! ( str -- ) {: s:str :}
   FNV:BASIS s FNV:BYTES HASH-CAP 1- and PROBE !
   begin SLOT-ID 0<> while
      SLOT-ID 1- FILE$ s STR:= if exit then
      PROBE @ 1+ HASH-CAP 1- and PROBE !
   repeat ;

: INTERN ( str -- n ) {: s:str :}
   s PROBE!
   SLOT-ID 0<> if SLOT-ID 1- exit then
   FILE-N @ HASH-CAP 2 / >= if
      s" load graph: more files than HASH-CAP holds" type cr
      E-TBL-BOUNDS throw
   then
   s FILE-ADD {: id:n :}
   id 1+ PROBE @ HASH-SLOT !
   id ;

: GRAPH-RESET ( -- )
   0 PATH-U ! 0 FILE-N ! 0 EDGE-N !
   HASH-CAP 0 ?do 0 i HASH-SLOT ! loop ;

: EDGE+ ( n n bool -- ) {: id:n line:n import:bool :}
   EDGE-N @ 1+ EDGES-RESERVE
   EDGE-N @ 1+ EDGE-LINE-RESERVE
   EDGE-N @ 1+ EDGE-IMPORT-RESERVE
   id EDGE-N @ EDGES !
   line EDGE-N @ EDGE-LINE !
   import EDGE-N @ EDGE-IMPORT !
   EDGE-N @ 1+ EDGE-N ! ;

\ A reference names its file from the tree root; a path that names no file is
\ not an edge, and one holding a 0 byte names none. A launch is followed only
\ into a Forth source: a launched script or data file is not lexed.
: REF ( ^u8 n n n -- )
   {: a:^ u:n line:n kind:n :}
   kind LOAD-REFS:LAUNCHES <> {: import:bool :}
   a u >str 0 STR:INDEX-OF MATCH option
      some OF drop exit ENDOF
      none OF ENDOF
   ;MATCH
   a u >str FS:FILE? 0= if exit then
   a u >str SOURCE-ROOT:CANONICAL drop {: path:str :}
   import 0= path s" .f" STR:ENDS-WITH? 0= and if exit then
   path INTERN line import EDGE+ ;

: SCAN ( n -- ) {: id:n :}
   EDGE-N @ id EDGE-OFF !
   id FILE$ LINT-SOURCE:LOAD
   LINT-SOURCE:TEXT LINT-LEX:SOURCE
   LINT-LEX:ERROR? if
      s" load graph: cannot lex " type id FILE$ type cr
      E-SUITE-TEST throw
   then
   [: REF ;] LOAD-REFS:EACH
   EDGE-N @ id EDGE-OFF @ - id EDGE-CNT ! ;

\ A file a test loads; a path that names no file is not read.
: TEST-FILE ( n bool str -- )
   {: idx:n entry:bool s:str :}
   s FS:FILE? if s SOURCE-ROOT:CANONICAL drop INTERN drop then ;

public

\ Files are numbered from 0 in the order they are found, so a scan's new files
\ come after it and each is scanned once. Call it once the registry and its
\ TEST:ONLY choice are complete, before the readers below.
: READ ( -- )
   GRAPH-RESET
   [: TEST-FILE ;] TEST:VISIT-LOAD-FILES
   0 begin dup FILE-N @ < while dup SCAN 1+ repeat drop ;

\ A file's loads are EDGE-COUNT consecutive edges from EDGE-FIRST, in source
\ order; each names the file loaded, the line naming it and whether it is an
\ import or a launch.

: FILE-COUNT ( -- n )
   FILE-N @ ;

\ The id of a file READ read, by any path naming it. Any other path is rejected:
\ a file the walk never read has no loads to trust.
: FILE-ID ( str -- n ) {: s:str :}
   s SOURCE-ROOT:CANONICAL drop PROBE!
   SLOT-ID 0<> if SLOT-ID 1- exit then
   s" load graph: not a file of the load graph: " type s type cr
   E-SUITE-TEST throw ;

EXPORT FILE$

: EDGE-FIRST ( n -- n )
   EDGE-OFF @ ;

: EDGE-COUNT ( n -- n )
   EDGE-CNT @ ;

: EDGE-TO ( n -- n )
   EDGES @ ;

: EDGE-LINE@ ( n -- n )
   EDGE-LINE @ ;

: EDGE-IMPORT? ( n -- bool )
   EDGE-IMPORT @ ;

;package
