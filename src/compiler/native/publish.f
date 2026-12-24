\ publish.f - commit one sealed native emission to its pending dictionary record.
\ Every rejection precedes the code window; the commit only copies accepted bytes
\ and publishes the record. The code region is the running engine's: an emission
\ sealed for any machine but NABI:BINDING's is rejected first. A shadow target's
\ routine is filed with the record past the window
\ (src/compiler/native/shadow.f).

require src/lib/prelude.f
require src/lib/error.f
require src/core/does-clause.f
require src/core/checker.f
require src/core/check-hook.f
require src/compiler/target.f
require src/compiler/binding.f
require src/compiler/native/abi.f
require src/compiler/native/checker-owner.f
require src/compiler/native/dict.f
require src/compiler/native/does-frame.f
require src/compiler/native/emission.f
require src/compiler/native/shadow.f
require src/compiler/workspace.f

package NPUB

private

EXPORT CODE-RECLAIM:TRUNCATE
EXPORT XREF:XREF-EXT?

: CODE-WINDOW ( str n -- ) {: s:str dst:n :}
   s STR:DATA dst s STR:LEN code-publish ;

\ Unflushed bytes: a trailer, which no fetch reads, and an import's code, which
\ the link flushes with the rest of its part.
: PLACE-WINDOW ( str n -- ) {: s:str dst:n :}
   s STR:DATA dst s STR:LEN code-place ;

\ Retargets only the pending record: a live record keeps the entry its
\ occurrence was issued with.
: PUBLISH-REC ( n n -- )
   ndict@ xref-retarget ;

: WIDE-REC ( -- )
   wide-mark ;

: APPEND-PENDING ( n -- )
   ndict-append ;

\ Where cp stood at the pending definition's open: its long name's copy is
\ all the open placed.
: OPEN-CP ( ^n -- n ) {: rec:^ :}
   rec XREF-EXT? 0= if cp@ exit then
   rec XREF-NAME-SLOT XREF-CELL@ ;

\ Rejects size bytes of code the ceiling has no room for after the pending
\ definition's name, measured from its open; a rejection leaves cp there, so
\ the rejected definition's name copy is reused.
: CODE-ROOM ( n -- ) {: size:n :}
   ndict@ XREF-REC {: rec:^ :}
   rec XREF-NAME$ {: name:str :}
   rec OPEN-CP {: at:n :}
   name size at CODE-SPACE:FITS? 0= if at TRUNCATE then
   name name size at CODE-SPACE:ROOM ;

\ The bytes size bytes of code and the u bytes written after them take: each
\ write starts on a code slot.
: TRAILED-SIZE ( n n -- n ) {: size:n u:n :}
   size CODE-SPACE:SLOTS u CODE-SPACE:SLOTS + ;

\ The code slot size bytes go to.
: ROOM-CK ( n -- n )
   CODE-ROOM cp@ ;

: PLACE-CK ( n -- ) {: fn:n :}
   NEMIT:PLACED? 0= if exit then
   NEMIT:PLACEMENT fn <> if E-NPUB-PLACE throw then ;

: VALIDATE-EMISSION ( n -- n ) {: size:n :}
   size ROOM-CK {: fn:n :}
   fn PLACE-CK
   fn ;

: PLACE ( n n -- ) {: fn:n size:n :}
   NEMIT:BYTES size >str fn CODE-WINDOW ;

: COMMIT ( n n -- ) {: fn:n size:n :}
   fn size PLACE
   fn size PUBLISH-REC ;

\ One routine's commit, held where COMMIT-OWNED's quotations read it. Compiler
\ working storage: an image carries none of it.
0 CWORK-VARIABLE HELD-IDX n
0 CWORK-VARIABLE HELD-FN n
0 CWORK-VARIABLE HELD-SIZE n
0 CWORK-VARIABLE HELD-DEFER n           \ a defer body's dispatch cell, or 0
0 CWORK-VARIABLE HELD-STEPS ^u8         \ a copy word's steps trailer
0 CWORK-VARIABLE HELD-STEPS-U n         \ its bytes, or 0

2 cells constant TRAILER-BYTES
create TRAILER TRAILER-BYTES allot

: TRAILER-PLACE ( n n -- ) {: cell:n slot:n :}
   DEFER-MAGIC TRAILER !
   cell TRAILER CELL + !
   TRAILER TRAILER-BYTES >str slot PLACE-WINDOW ;

\ A record a trailer follows ends at it: its span runs to the trailer's slot.
: TRAILED ( n -- n ) {: fn:n :}
   cp@ {: slot:n :}
   fn slot fn - PUBLISH-REC
   slot ;

\ A defer's trailer names the dispatch cell its body jumps through (layout.f
\ DEFER-MAGIC).
: DEFER-TRAILER ( n n -- ) {: fn:n cell:n :}
   cell  fn TRAILED  TRAILER-PLACE ;

\ A copy word's trailer holds its steps.
: STEPS-TRAILER ( n n str -- ) {: idx:n fn:n s:str :}
   s  fn TRAILED  PLACE-WINDOW
   idx XREF-REC XREF:MARK-COPY ;

\ ---- the units trailer ---------------------------------------------------------
\ Units past an emission's first are passed as a string of u32 offsets from its
\ start, empty for an emission of one unit.
DYNAMIC-BUFFER OFFS-BUF u8
DYNAMIC-BUFFER UNIT-BUF u8

\ A `does>` clause's companion record k shares its definer's units trailer.
: COMPANION-UNITS ( str n -- ) {: offs:str k:n :}
   offs STR:LEN 0= if exit then
   k XREF-REC XREF:MARK-UNITS ;

public
\ NEMIT's sealed functions past the first, as such a string, which holds until
\ the next NEMIT-UNITS.
: NEMIT-UNITS ( -- str )
   NEMIT:FUNCTIONS 1 - 0 max {: k:n :}
   k 1 + 4 * OFFS-BUF-RESERVE
   k 0 ?do  i 1 + NEMIT:FUNCTION-OFFSET@  i 4 * OFFS-BUF LE:U32!  loop
   0 OFFS-BUF k 4 * >str ;
private

\ The code bytes a units trailer for offsets offs takes.
: UNITS-BYTES ( str -- n ) {: offs:str :}
   offs STR:LEN 0= if 0 exit then
   offs STR:LEN 4 / NDICT:UNITS-SIZE CODE-SPACE:SLOTS ;

\ Record idx's units trailer for offs, at CP, the code slot past its code at fn
\ and any other trailer, with the register shape's pass values in and out.
: SHAPED-TRAILER ( n n str n n -- ) {: idx:n fn:n offs:str in:n out:n :}
   offs STR:LEN 0= if exit then
   cp@ {: u:n :}
   offs STR:LEN 4 / {: k:n :}
   k NDICT:UNITS-SIZE UNIT-BUF-RESERVE
   k 0 UNIT-BUF LE:U32!
   k 0 ?do
      u  fn offs STR:DATA i 4 * + LE:U32@ +  -  i 1 + 4 * UNIT-BUF LE:U32!
   loop
   in out NDICT:SHAPE-WORD  k 1 + 4 * UNIT-BUF LE:U32!
   0 UNIT-BUF k NDICT:UNITS-SIZE >str u PLACE-WINDOW
   idx XREF-REC XREF:MARK-UNITS ;

\ The units trailer of the emission NEMIT holds, with its shape.
: UNITS-TRAILER ( n n str -- ) NEMIT:SHAPE SHAPED-TRAILER ;

public
\ keep-call, once KEEPABLE? holds: the newest record, if a copy word, becomes
\ the plain word PUBLISH-CODE lays: its steps trailer goes and its units
\ trailer moves down into their slot.
: UNCOPY ( -- )
   ndict@ 1 - {: idx:n :}
   idx XREF-REC {: rec:^ :}
   rec XREF-FLAGS DNAME-COPY and 0= if exit then
   rec XREF-START {: fn:n :}
   rec NDICT:UNITS-AT {: u:n :}
   u 0= if 0 else u NDICT:UNITS-MORE then {: k:n :}
   u NDICT:UNIT-SHAPE {: in:n out:n :}
   k 4 * OFFS-BUF-RESERVE
   k 0 ?do  u i NDICT:UNIT-START fn -  i 4 * OFFS-BUF LE:U32!  loop
   rec XREF:CLEAR-COPY
   fn rec XREF-LEN + TRUNCATE
   idx fn  0 OFFS-BUF k 4 * >str  in out SHAPED-TRAILER ;
private

: COMMIT-DEFER ( n n n -- ) {: fn:n size:n cell:n :}
   fn size PLACE
   fn cell DEFER-TRAILER ;

: COMMIT-COPY ( n n n str -- ) {: idx:n fn:n size:n s:str :}
   fn size PLACE
   idx fn s STEPS-TRAILER ;

: COMMIT-HELD ( -- )
   HELD-STEPS-U @ 0<> if
      HELD-IDX @ HELD-FN @ HELD-SIZE @  HELD-STEPS @ HELD-STEPS-U @ >str
      COMMIT-COPY exit
   then
   HELD-DEFER @ 0<> if
      HELD-FN @ HELD-SIZE @ HELD-DEFER @ COMMIT-DEFER exit
   then
   HELD-FN @ HELD-SIZE @ COMMIT ;

: COMMIT-OWNED-BODY ( -- )
   0 CHECKER-OWNER:WRITE-WINDOW
   COMMIT-HELD ;

\ The held routine is cleared on every exit, so a rejected commit leaves nothing
\ the next one could read.
: COMMIT-OWNED ( n n n n str -- ) {: idx:n fn:n size:n cell:n s:str :}
   idx HELD-IDX !  fn HELD-FN !  size HELD-SIZE !
   cell HELD-DEFER !  s STR:DATA HELD-STEPS !  s STR:LEN HELD-STEPS-U !
   [: COMMIT-OWNED-BODY ;]
   [: 0 HELD-IDX !  0 HELD-FN !  0 HELD-SIZE !  0 HELD-DEFER !
      0 HELD-STEPS-U ! ;] finally ;

: PENDING-IDX ( -- n )
   ndict@ ;

: PENDING-CK ( n -- ) {: idx:n :}
   idx PENDING-IDX <> if E-NPUB-PENDING throw then
   idx XREF-REC XREF-WORDLIST {: wid:n :}
   wid 0 < if E-NPUB-PENDING throw then           \ a package or retired record
   idx XREF-REC XREF-FLAGS {: f:n :}
   f DNAME-INT and 0<> if E-NPUB-PENDING throw then
   f DNAME-IMM and 0<> if E-NPUB-PENDING throw then ;

: TARGET-CK ( -- )
   NEMIT:ARCH NABI:BINDING CBIND:TARGET@ CTARGET:ARCH@ CTARGET-ARCH:EQ
   0= if E-NPUB-TARGET throw then ;

: PENDING-PROVE ( -- n n n )
   TARGET-CK
   NEMIT:SIZE {: size:n :}
   PENDING-IDX {: idx:n :}
   idx PENDING-CK
   size VALIDATE-EMISSION {: fn:n :}
   idx fn size ;

: DOES-NAME-PAD ( n -- n )
   XREF-REC XREF-NAME$ STR:LEN
   DOES-CLAUSE:SUFFIX$ STR:LEN + CODE-SPACE:SLOTS ;

\ The definer's `does>` rejected a clause with no record left. offs are the
\ emission's units past its first.
: DOES-PROVE ( n str -- n n n n ) {: fun:n offs:str :}
   PENDING-PROVE {: idx:n fn:n size:n :}
   idx DOES-NAME-PAD {: pad:n :}
   size CODE-SPACE:SLOTS pad + offs UNITS-BYTES + CODE-ROOM
   fun NEMIT:FUNCTION-OFFSET@ {: off:n :}
   off 0 <= if E-NPUB-OFFSET throw then
   idx fn size off ;

\ Callers decide whether to consume checker facts. Trailer s holds a copy
\ word's steps, whole instructions; an empty s is none.
: PUBLISH-CODE ( str -- ) {: s:str :}
   PENDING-PROVE {: idx:n fn:n size:n :}
   NEMIT-UNITS {: offs:str :}
   size s STR:LEN TRAILED-SIZE offs UNITS-BYTES + CODE-ROOM
   fn NSHADOW:SOURCE-FUNS
   idx fn size 0 s COMMIT-OWNED
   idx fn offs UNITS-TRAILER
   idx NSHADOW:PUBLISH
   idx APPEND-PENDING ;

EXPORT CHECK:REC-WIDE-PUBLISH

public

\ Each publishes the emission NEMIT holds sealed, so it runs before
\ NEMIT:CLEAR clears it.
: PUBLISH-PENDING ( -- )
   s" " PUBLISH-CODE  REC-WIDE-PUBLISH ;

: PUBLISH-RAW ( -- )
   s" " PUBLISH-CODE ;

: PUBLISH-RAW-COPY ( str -- )
   PUBLISH-CODE ;

: PUBLISH-PENDING-DEFER ( n -- ) {: cell:n :}
   PENDING-PROVE {: idx:n fn:n size:n :}
   NEMIT-UNITS {: offs:str :}
   size TRAILER-BYTES TRAILED-SIZE offs UNITS-BYTES + CODE-ROOM
   fn NSHADOW:SOURCE-FUNS
   idx fn size cell s" " COMMIT-OWNED
   idx fn offs UNITS-TRAILER
   idx NSHADOW:PUBLISH
   idx APPEND-PENDING
   REC-WIDE-PUBLISH ;

: PUBLISH-PENDING-COPY ( str -- )
   PUBLISH-CODE  REC-WIDE-PUBLISH ;

: PUBLISH-PENDING-DOES ( n -- ) {: fun:n :}
   NEMIT-UNITS {: offs:str :}
   fun offs DOES-PROVE {: idx:n fn:n size:n off:n :}
   fn NSHADOW:SOURCE-FUNS
   idx fn size 0 s" " COMMIT-OWNED
   idx fn offs UNITS-TRAILER
   idx NSHADOW:PUBLISH
   fn off + size off - does-record
   offs idx 1+ COMPANION-UNITS
   idx APPEND-PENDING
   DOES--FRAME-INPUT:PUBLISH DOES-FRAME:MOVE
   REC-WIDE-PUBLISH
   idx 1+ APPEND-PENDING
   DOES--FRAME-INPUT:COMMIT DOES-FRAME:MOVE ;

: NEXT-SLOT ( -- n )
   cp@ ;

: IN-REGION? ( n -- bool ) {: t:n :}
   t CODE:START < if false exit then
   t CODE:END < ;

private

: HOST-X64? ( -- bool )
   NABI:BINDING CBIND:TARGET@ CTARGET:ARCH@
   CTARGET-ARCH:X86-64 CTARGET-ARCH:EQ ;

: IMPORT-ALIGNED? ( n -- bool )
   HOST-X64? if drop true else 3 and 0= then ;

\ Place a prepared body after the pending record's checks; `pad` is room the
\ caller writes past the body, its units trailer's included.
: IMPORT-CODE ( str n -- n n ) {: code:str pad:n :}
   code STR:LEN {: size:n :}
   PENDING-IDX {: idx:n :}
   idx PENDING-CK
   size 0 <= size IMPORT-ALIGNED? 0= or if E-NPUB-RELOC throw then
   size pad TRAILED-SIZE ROOM-CK {: fn:n :}
   code fn PLACE-WINDOW
   fn size PUBLISH-REC
   idx fn ;

: IMPORT-MARKS ( bool -- )
   if WIDE-REC then ;

public

\ A prepared definition reuses the interpreter's pending record, whose name and
\ wordlist the source definition wrote. All references are prepared before
\ this call. Each import takes the body's units past its first as offs, as
\ NEMIT-UNITS states them, and its register shape in out, as NEMIT:SHAPE states it,
\ and lays their trailer as a fresh publication does.
: IMPORT-PENDING ( str bool str n n -- n )
   {: code:str wide:bool offs:str in:n out:n :}
   code offs UNITS-BYTES IMPORT-CODE {: idx:n fn:n :}
   idx fn offs in out SHAPED-TRAILER
   idx APPEND-PENDING
   wide IMPORT-MARKS
   idx ;

\ A prepared `does>` definer: its `;does` clause starts `off` bytes into the
\ body and publishes as the next record, as PUBLISH-PENDING-DOES lays it out.
\ The checker slice installed beside it carries the clause's checker facts.
\ PART-FRESH? links a part only when its records fit, so the clause has its record.
: IMPORT-PENDING-DOES ( str bool n str n n -- n )
   {: code:str wide:bool off:n offs:str in:n out:n :}
   off 0 <= off code STR:LEN >= or off IMPORT-ALIGNED? 0= or
   if E-NPUB-RELOC throw then
   PENDING-IDX {: idx:n :}
   code idx DOES-NAME-PAD offs UNITS-BYTES + IMPORT-CODE {: at:n fn:n :}
   at fn offs in out SHAPED-TRAILER
   fn off + code STR:LEN off - does-record
   offs at 1+ COMPANION-UNITS
   at APPEND-PENDING
   wide IMPORT-MARKS
   at 1+ APPEND-PENDING
   at ;

\ The trailer follows the host's aligned code slot, as for a fresh defer.
: IMPORT-PENDING-DEFER ( str bool n str n n -- n )
   {: code:str wide:bool cell:n offs:str in:n out:n :}
   code TRAILER-BYTES offs UNITS-BYTES + IMPORT-CODE {: idx:n fn:n :}
   fn cell DEFER-TRAILER
   idx fn offs in out SHAPED-TRAILER
   idx APPEND-PENDING
   wide IMPORT-MARKS
   idx ;

\ The steps' trailer follows the host's code slot, as for a fresh copy word.
: IMPORT-PENDING-COPY ( str bool str str n n -- n )
   {: code:str wide:bool s:str offs:str in:n out:n :}
   code s STR:LEN CODE-SPACE:SLOTS offs UNITS-BYTES + IMPORT-CODE {: idx:n fn:n :}
   idx fn s STEPS-TRAILER
   idx fn offs in out SHAPED-TRAILER
   idx APPEND-PENDING
   wide IMPORT-MARKS
   idx ;

\ A record for code already in place, a kernel primitive's: the pending record
\ takes its entry and recorded span, and nothing is placed.
: IMPORT-ENTRY ( n n -- n )
   {: entry:n size:n :}
   PENDING-IDX {: idx:n :}
   idx PENDING-CK
   entry size PUBLISH-REC
   idx APPEND-PENDING
   idx ;

seal-package
;package
