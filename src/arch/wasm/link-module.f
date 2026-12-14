\ link-module.f - LINKER's Wasm writer: a stripped program's placed emissions and
\ the link's copy of its data, handed to WLINK and written as one module. It
\ rejects by name every kernel word the program reaches that no kernel-words.f
\ word provides and no routine of link-routines.f answers; a kernel word
\ resolves to its routine when the module has one. Every record enters its
\ emission at a function: a definition at function 0, a does> companion at its
\ clause's function (NSHADOW:TAKE-DOES).
require src/core/exit-status.f
require src/lib/error.f
require src/lib/fs-mutate.f
require src/lib/le.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/os-memory.f
require src/habu/layout.f
require src/habu/address-cells.f
require src/compiler/native/emission.f
require src/compiler/native/shadow.f
require src/arch/wasm/link.f
require src/arch/wasm/link-kernel.f
require src/arch/wasm/link-routines.f
require src/habu/linker.f
require src/habu/link-band.f
require src/habu/link-copy.f
require src/arch/wasm/code.f
require src/arch/wasm/profile.f

package LINKER
private

TYPED-VARIABLE WASM-NAMES? bool

package WASM
private

\ A function handle is the count of functions added before it: emission e's
\ function k is `e FIRST @ k +`.
DYNAMIC-BUFFER FIRST n               \ placed emission e's first function's handle
DYNAMIC-BUFFER SLOTS n               \ function handle h's table slot, 0 for none
DYNAMIC-BUFFER DEAD n                \ 1 when captured function h's body is `unreachable`
DYNAMIC-BUFFER DEAD-BODY u8
variable NFUN                        \ the handles added
DYNAMIC-BUFFER REJECTED n             \ the host addresses no function answers, each once
variable REJECTED-N
DYNAMIC-BUFFER KERNEL-HOST n         \ kernel routine r's host address
DYNAMIC-BUFFER KERNEL-HANDLE n       \ kernel routine r's function handle
variable KERNEL-N                    \ the kernel routines this link added
variable DICT-OFF                    \ engine DATA offset of the first row
variable DICT-U                      \ bytes of engine rows, not of their names
variable DICT-END                    \ next byte for an extended name
DREC BUFFER: DICT-ROW


\ The end of emission e's function k: the next function's offset, or e's size.
: FUNCTION-END ( n n -- n )
   {: e:n k:n :}
   k 1+ e NSHADOW:FUNCTIONS < if e k 1+ NSHADOW:FUNCTION-OFFSET@ exit then
   e NSHADOW:SIZE ;


\ No locals, then `unreachable`.
: DEAD-BODY$ ( -- str )
   3 DEAD-BODY-RESERVE
   0 0 DEAD-BODY c!  WCODE:OP-UNREACHABLE 1 DEAD-BODY c!  WCODE:OP-END 2 DEAD-BODY c!
   0 DEAD-BODY 3 >str ;

\ Placed emission e's functions, added in order as WLINK's captured functions.
\ One in a dead record's range keeps its index with the body `unreachable`
\ and no sites: a placed definer's own unit calls create, `,` and does-patch,
\ which a module has no function for.
: FUNCTIONS+ ( n -- )
   {: e:n :}
   NFUN @ e FIRST !
   e NSHADOW:FUNCTIONS 0 ?do
      e i NSHADOW:FUNCTION-OFFSET@ {: at:n :}
      e i FUNCTION-END {: end:n :}
      e at LIVE-AT? {: live:bool :}
      live if e NSHADOW:BYTES at +  end at - >str else DEAD-BODY$ then
      0 0 1 WLINK-ORIGIN:CAPTURED WLINK:FUNCTION+ {: h:n :}
      h NFUN @ <> if E-COMP-STATE throw then
      h 1+ SLOTS-RESERVE  0 h SLOTS !
      h 1+ DEAD-RESERVE  live if 0 else 1 then h DEAD !
      1 NFUN +!
   loop ;


\ Emission e's function holding byte offset at.
\ Function 0 exists: every T0 emission opens at least one unit.
: HOLDER ( n n -- n )
   {: e:n at:n :}
   0
   e NSHADOW:FUNCTIONS 0 ?do
      e i NSHADOW:FUNCTION-OFFSET@ at <= if drop i then
   loop ;


: REJECT ( n -- )
   {: a:n :}
   REJECTED-N @ 0 ?do i REJECTED @ a = if unloop exit then loop
   REJECTED-N @ 1+ REJECTED-RESERVE
   a REJECTED-N @ REJECTED !  1 REJECTED-N +! ;


\ Host address a's kernel routine handle, or -1 when the module has no routine
\ for the kernel word entering there; each routine is added once per link.
: KERNEL-FUNCTION ( n -- n )
   {: a:n :}
   KERNEL-N @ 0 ?do i KERNEL-HOST @ a = if i KERNEL-HANDLE @ unloop exit then loop
   a NAME-AT ROUTINE-BODY {: body:str has:bool :}
   has 0= if -1 exit then
   body  0 0 1 WLINK-ORIGIN:KERNEL WLINK:FUNCTION+ {: h:n :}
   h NFUN @ <> if E-COMP-STATE throw then
   h 1+ SLOTS-RESERVE  0 h SLOTS !
   1 NFUN +!
   KERNEL-N @ 1+ KERNEL-HOST-RESERVE  KERNEL-N @ 1+ KERNEL-HANDLE-RESERVE
   a KERNEL-N @ KERNEL-HOST !  h KERNEL-N @ KERNEL-HANDLE !
   1 KERNEL-N +!
   h ;


\ Host address a's function handle, or -1 once rejected: a record's entry, a
\ quotation's function, then a kernel routine.
: CALLEE ( n -- n )
   {: a:n :}
   a TARGET-REC {: r:n :}
   r 0 >= if
      r NSHADOW:EMISSION@ {: e2:n :}
      e2  r NSHADOW:ENTRY@  OWN-FUNCTION {: j:n :}
      e2 PLACED @ 0= if a REJECT -1 exit then
      e2 FIRST @ j + exit
   then
   a NSHADOW:SOURCE-FUNCTION {: qe:n f:n :}
   qe 0 >= if
      qe PLACED @ 0<> if qe FIRST @ f + exit then
   then
   a KERNEL-FUNCTION {: k:n :}
   k 0 >= if k exit then
   a REJECT -1 ;


\ Emission e's site value v: a function of e, else the host address CALLEE resolves.
: SITE-CALLEE ( n n -- n )
   {: e:n v:n :}
   e v OWN-FUNCTION {: k:n :}
   k 0 >= if e FIRST @ k + exit then
   v CALLEE ;


\ Handle h's table slot, given one the first time a code address names h.
: SLOT ( n -- n )
   {: h:n :}
   h SLOTS @ {: s:n :}
   s 0<> if s exit then
   h WLINK:TABLE+ {: new:n :}
   new h SLOTS !
   new ;


\ Emission e's call site c; a call field starts one byte past the site and is
\ counted from its function's first byte. The does> slot a clause patched
\ becomes a call of the clause.
: CALL-SITE+ ( n n -- )
   {: e:n c:n :}
   e c NSHADOW:CALL-SITE@ {: at:n :}
   e at HOLDER {: k:n :}
   e FIRST @ k + {: f:n :}
   f DEAD @ 0<> if exit then
   at e k NSHADOW:FUNCTION-OFFSET@ - {: off:n :}
   e c NSHADOW:CALL-TARGET@ {: a:n :}
   a DROPPED-NOTE? if f off WLINK:NO-CALL! exit then
   e a SITE-CALLEE {: h:n :}
   h 0< if exit then
   e c NSHADOW:PATCH-CALL? if f off h WLINK:SLOT-CALL+ exit then
   f off 1+ h WLINK:CALL+ ;

: CALLS+ ( n -- )
   {: e:n :}
   e NSHADOW:CALL-SITES 0 ?do e i CALL-SITE+ loop ;


\ Emission e's address site c, its field as a call site's is.
: ADDR-SITE+ ( n n -- )
   {: e:n c:n :}
   e c NSHADOW:ADDR-SITE@ {: at:n :}
   e at HOLDER {: k:n :}
   e FIRST @ k + {: f:n :}
   f DEAD @ 0<> if exit then
   at 1+ e k NSHADOW:FUNCTION-OFFSET@ - {: field:n :}
   e c SITE-VALUE {: v:n :}
   e c NSHADOW:ADDR-SITE-KIND@ {: kind:n :}
   kind NEMIT:ADDR-DATA = if f field NEMIT:ADDR-DATA  v DATA-OFFSET  WLINK:ADDRESS+ exit then
   kind NEMIT:ADDR-CODE <> if E-COMP-STATE throw then
   e v SITE-CALLEE {: h:n :}
   h 0< if exit then
   f field NEMIT:ADDR-CODE  h SLOT  WLINK:ADDRESS+ ;

: ADDRS+ ( n -- )
   {: e:n :}
   e NSHADOW:ADDR-SITES 0 ?do e i ADDR-SITE+ loop ;


\ A kept address cell: a data cell's image offset, or an xt cell's function's
\ table slot.
: KEPT-CELL+ ( n -- )
   {: entry:n :}
   entry IMAGE-OFF {: off:n :}
   off CELL-FITS
   entry CELL-VALUE {: v:n :}
   v 0= if exit then
   entry DATA-ENTRY? if off NEMIT:ADDR-DATA  v DATA-OFFSET  WLINK:DATA-CELL+ exit then
   v CALLEE {: h:n :}
   h 0< if exit then
   off NEMIT:ADDR-CODE  h SLOT  WLINK:DATA-CELL+ ;


\ The record for host address a, through its help; the caller ends it.
: REJECTED. ( n -- )
   {: a:n :}
   a NAME-AT {: name:str :}
   s" E-WASM-NO-KERNEL-WORD" REJECTION:OPEN
   s" the program reaches " REJECTION:EMIT-STR
   name STR:LEN 0= if
      s" the kernel code at " REJECTION:EMIT-STR  a REJECTION:EMIT-N
   else
      s" `" REJECTION:EMIT-STR  name REJECTION:EMIT-STR  s" `" REJECTION:EMIT-STR
   then
   s" , which a Wasm module does not provide" REJECTION:EMIT-STR
   REJECTION:HELP
   s" call a word src/arch/wasm/kernel-words.f provides instead, or build for a native target"
   REJECTION:EMIT-STR ;

\ Shadow record s's entry function, by the name the program's map gives
\ the record.
: RECORD-NAME+ ( n -- )
   {: s:n :}
   s NSHADOW:EMISSION@ {: e:n :}
   e PLACED @ 0= if exit then
   e  s NSHADOW:ENTRY@  OWN-FUNCTION {: j:n :}
   j 0< if exit then
   e FIRST @ j + {: h:n :}
   h DEAD @ 0<> if exit then
   s NSHADOW:RECORD@ XREF-REC XREF-NAME$  h WLINK:NAME! ;

\ A quotation's function, which no word enters, stays unnamed.
: NAMES+ ( -- )
   NSHADOW:RECORDS 0 ?do  i RECORD-NAME+  loop
   KERNEL-N @ 0 ?do
      i KERNEL-HOST @ NAME-AT  i KERNEL-HANDLE @ WLINK:NAME!
   loop ;

: ENGINE-REJECTIONS ( -- )
   s" E-WASM-NO-KERNEL-WORD" REJECTION:OPEN
   s" the portable engine has unresolved kernel providers" REJECTION:EMIT-STR
   REJECTED-N @ 0 ?do
      s" missing" REJECTION:NOTE
      i REJECTED @ NAME-AT {: name:str :}
      name STR:LEN 0= if i REJECTED @ REJECTION:EMIT-N else
         96 REJECTION:EMIT1 name REJECTION:EMIT-STR 96 REJECTION:EMIT1
      then
   loop
   REJECTION:HELP
   s" add the missing portable providers before publishing the engine image" REJECTION:EMIT-STR
   EXIT-STATUS:REJECTED REJECTION:STOP ;

: REJECTIONS ( bool -- ) {: engine:bool :}
   REJECTED-N @ 0= if exit then
   engine if ENGINE-REJECTIONS then
   REJECTED-N @ 0 ?do
      i REJECTED @ REJECTED.
      i 1+ REJECTED-N @ < if REJECTION:KEEP then
   loop
   EXIT-STATUS:REJECTED REJECTION:STOP ;

\ Every placed emission's functions, in emission order, before any site is read.
: EMISSIONS+ ( -- )
   WLINK:RESET  0 NFUN !  0 REJECTED-N !  0 KERNEL-N !
   NSHADOW:EMISSIONS FIRST-RESERVE
   NSHADOW:EMISSIONS 0 ?do
      -1 i FIRST !
      i PLACED @ 0<> if i FUNCTIONS+ then
   loop
   NSHADOW:EMISSIONS 0 ?do
      i PLACED @ 0<> if i CALLS+  i ADDRS+ then
   loop ;


\ The copy's kept cells; the index mapping address is zeroed, as link-data.f
\ HEADER-CELLS zeroes it.
: DATA+ ( -- )
   KEPT-COPY
   ['] KEPT-CELL+ EACH-KEPT
   0 ADDRESS-CELLS:INDEX-CELL COPY-AT LE:U64! ;

\ The copy's bytes [from, to) at the same offsets of WLINK's image.
: RUN-BYTES ( n n -- )
   {: from:n to:n :}
   from COPY-AT  to from -  >str  from WLINK:DATA-BYTES! ;

\ Seed rows have the same fields as the native record. Wasm function
\ handles relocate through CALLEE and SLOT; the link never copies a host
\ code address or extended-name pointer. Checked facts already live in
\ engine DATA, and exported facts share their originating row.
: DICT-NAMES ( -- n )
   0 ndict@ FIRST-REC @ ?do
      i XREF-REC {: row:^ :}
      row XREF-FLAGS DNAME-EXT and 0<> if row XREF-NAME$ STR:LEN + then
   loop ;

: DICT-CELL! ( n n -- ) {: value:n cell:n :}
   value DICT-ROW cell cells + LE:U64! ;

: DICT-NAME+ ( ^n -- ) {: row:^ :}
   row XREF-FLAGS DNAME-EXT and 0= if
      row XREF-NAME-SLOT XREF-CELL@ XREF-NAME-SLOT DICT-CELL! exit
   then
   row XREF-NAME$ {: name:str :}
   DICT-END @ {: off:n :}
   name off WLINK:DATA-BYTES!
   off WPROF:DATA-VA + XREF-NAME-SLOT DICT-CELL!
   name STR:LEN DICT-END +! ;

: DICT-RECORD+ ( n -- )
   {: r:n :}
   r XREF-REC {: row:^ :}
   row XREF-WORDLIST {: wid:n :}
   wid XREF:PACKAGE-WL? if
      row XREF-PKG-PUBLIC r WID-MAP XREF-START-SLOT DICT-CELL!
      row XREF-PKG-PRIVATE r WID-MAP XREF-LEN-SLOT DICT-CELL!
      row XREF-FLAGS XREF-FLAGS-SLOT DICT-CELL!
      row CK-REC-FACTS-SLOT XREF-CELL@ CK-REC-FACTS-SLOT DICT-CELL!
   else
      row XREF-START {: entry:n :}
      entry 0<> if entry CALLEE dup 0 >= if SLOT else drop 0 then else 0 then
      XREF-START-SLOT DICT-CELL!
      \ Wasm slots do not have machine byte spans, native copy trailers or
      \ quotation tables after code. The checked facts are unchanged.
      0 XREF-LEN-SLOT DICT-CELL!
      row XREF-FLAGS DNAME-UNITS DNAME-COPY or invert and XREF-FLAGS-SLOT DICT-CELL!
      r EXPORT-SOURCE {: src:n :}
      src 0 >= if -1 src FIRST-REC @ - -
      else row CK-REC-FACTS-SLOT XREF-CELL@ then CK-REC-FACTS-SLOT DICT-CELL!
   then
   row DICT-NAME+
   wid r WID-MAP XREF-WORDLIST-SLOT DICT-CELL!
   DICT-ROW DREC >str DICT-OFF @ r FIRST-REC @ - DREC * + WLINK:DATA-BYTES! ;

: DICT-PUBLISH ( -- )
   DICT-OFF @ DICT-U @ WLINK:ENGINE-DICTIONARY!
   0 SHADOW-AT !
   ndict@ FIRST-REC @ ?do i DICT-RECORD+ loop
   WIDN-CELL 0 FIRST-DYNAMIC-WID WIDN-CELL HOST@ + FIRST-WID - WLINK:DATA-CELL+
   POLICY-NDICT-CELL 0 DICT-U @ DREC / WLINK:DATA-CELL+
   DP-CELL NEMIT:ADDR-DATA DICT-END @ CELL 1- + -8 and WLINK:DATA-CELL+ ;

\ Sizes WLINK's DATA, including the engine's relocated record image if
\ present, then hands it the touched pages of the link copy.
: IMAGE+ ( bool -- ) {: engine:bool :}
   DATA-IMAGE-LEN {: u:n :}
   engine if
      u CELL 1- + -8 and DICT-OFF !
      ndict@ FIRST-REC @ - DREC * DICT-U !
      DICT-OFF @ DICT-U @ + DICT-END !
      DICT-END @ DICT-NAMES + CELL 1- + -8 and
   else u then WLINK:DATA-SIZE!
   HEAP:ALLOCATOR 0 [type] n VEC:NEW {: v:^ :}
   [: 0 COPY-AT u v OS-MEMORY:TOUCHED+
      v VEC:COUNT 0 ?do  v i VEC:AT @  v i 1+ VEC:AT @  RUN-BYTES  2 +loop ;]
   [: v VEC:DELETE ;] finally
   engine if DICT-PUBLISH then ;

public

\ Link the open space's stripped program into one Wasm module at the path, its reserve
\ calling map-anon; the header's DP, bounds and heap start stay as the copy holds them.
: WRITE-MODULE ( str bool -- )
   {: path:str engine:bool :}
   false GOING
   APP-ENTRY:XT-CELL SPACE-AT @ {: entry:n :}
   ROUTINES engine if REACH-ALL else REACH-DATA then
   EMISSIONS+
   DATA+
   entry CALLEE {: h:n :}
   s" map-anon" NAMED-ENTRY KERNEL-FUNCTION WLINK:RESERVE!
   WASM-NAMES? @ if NAMES+ then
   engine IMAGE+
   engine REJECTIONS
   path  h WLINK:LINK  FS:ATOMIC-WRITE-FILE ;

;package

public

\ Whether each Wasm module linked after this carries a name section.
: WASM-NAMES! ( bool -- ) WASM-NAMES? ! ;

;package
