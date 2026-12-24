\ ffi-callback.f - C callbacks into checked Habu: CALLBACK: NAME ( in -- out )
\ clauses ;CALLBACK declares a C entry; FFI-CB:ENTRY binds it to a context and
\ answers the C function pointer.
\ CALLBACK: NAME ( in -- out ) clauses ;CALLBACK generates
\   NAME           ( -- FFI-CB:callback )  the descriptor;
\   NAME-BODY      a TYPED-VARIABLE holding the checked body, typed from the
\                  declaration (i32/u32 read as n, ^u8 as ^u8);
\   NAME-ENTRY     ( -- n ) the address of the C entry, the one C calls;
\   NAME-DISPATCH  ( -- ) reads the arguments from the marshal frame, runs the
\                  body under catch and leaves the result for C, or the declared
\                  fallback after a throw; a body never stored throws
\                  E-FFI-CALLBACK-STATE.
\ Arguments are n, i32, u32, r, ^u8 and str (a pointer and a length), any
\ number, each where a FUNCTION: call places it: in a register, else in C's
\ stack; on Win64 by position. A result is n, i32, u32, r or none; a value
\ result needs `n FALLBACK` (r: `r FFALLBACK`), the answer C gets when the
\ body throws. The throw code is kept for FAULT@ until CLEAR.
\ The body may call C again, but a nested call shares the task's FFI scratch,
\ so a scratch area C reads through a pointer is not safe across it. It may
\ not UNBIND its own slot, keep a ^u8 argument past its return, or define:
\ exit $4F with a task live, exit 106 otherwise. TASK:PAUSE inside it only
\ yields, so TASK:HALT and TASK:KILL take effect after C returns.
\ C calling a slot that is unbound, whose context is busy on another thread or
\ has no outbound call in flight, or that names the caller context from a thread
\ with no region of its own fails closed: the thunk exits 106
\ (EXIT-STATUS:CALLBACK). A context admits one thread at a time; a second is
\ rejected, never made to wait.
\ A declaration defines words: declare every callback before the first task
\ starts. Drain C's calls before a binding ends. A capture drops idle bindings
\ and ends on a slot with a thread inside, so a stripped application binds in
\ its entry word.
\ STORAGE CLASS. PROCESS-WIDE: the slots, descriptor and dispatch tables and
\ fault cells are one set for the image. The tables grow contiguously and never
\ give a slot back, so a C pointer stays valid; bindings are task.f's.
require src/lib/error.f
require src/lib/string.f
require src/lib/codegen.f
require src/lib/ffi-abi.f
require src/lib/task.f
require src/habu/data-floor.f
require src/compiler/native/callback-stub.f

package FFI-CB
public

NEWTYPE callback

private
EXPORT BOOT:data-base
EXPORT BOOT:MAIN-REGION
EXPORT BOOT:xt!
EXPORT CHECK:INTRINSIC
EXPORT CHECK:INTRINSIC-TOP-ONLY
EXPORT SOURCE-ROOT:OPENED
EXPORT SOURCE-ROOT:CLOSED
EXPORT SOURCE-ROOT:NESTED-REJECT

\ A target word, so a cross build that runs ENTRY is rejected before it stores.
target
: MAIN-BASE ( -- ^n ) MAIN-REGION CELL-VIEW ;
host

CAST: >CALLBACK ( n -- callback )
CAST: CALLBACK>N ( callback -- n )
CAST: STUB-XT ( n -- [ n n -- ] )
CAST: ENTRY-XT ( n -- [ -- n ] )

: ARM-STUB ( n n -- )
   data-base NCOMP-DISPATCH:CALLBACK-STUB-CELL + @
   dup 0= if E-COMP-STATE throw then STUB-XT execute ;

: STUB-ENTRY ( -- n )
   data-base NCOMP-DISPATCH:CALLBACK-ENTRY-CELL + @
   dup 0= if E-COMP-STATE throw then ENTRY-XT execute ;

0 constant R-NONE
1 constant R-VALUE
2 constant R-FLOAT

\ Win64 passes argument k < 4 in integer register k or xmm k, by its type, so
\ one position counts both kinds, and the rest in C's stack by position.
: POSITIONAL? ( -- bool ) HB-TARGET-X86-64? HB-TARGET-WINDOWS? and ;

\ The marshal frame holds C's arguments as the engine's thunk parked them,
\ and a pointer argument is whatever address C passed.
CAST: N>CELLS ( n -- ^n )
CAST: N>FLOATS ( n -- ^r )
CAST: N>BYTES ( n -- ^u8 )

\ The thunk indexes one contiguous descriptor table by stable slot ID. The
\ native entry is a code address, opaque to Habu callers. It is registered as
\ an address cell only for image relocation and is never executed as a Habu xt.
0 cells constant DISPATCH-OFF
1 cells constant ENTRY-OFF
2 cells constant FAULT-OFF
3 cells constant FALLBACK-OFF
4 cells constant FFALLBACK-OFF
5 cells constant SLOT-BYTES
PERSISTED-PTR-VARIABLE TABLE
variable CAP
variable SLOTS

CAST: >DISPATCH-CELL ( ^n -- ^[ -- ] )
CAST: >FLOAT-CELL ( ^n -- ^r )
CAST: >ENTRY-XT ( n -- [ -- ] )

: SLOT-CELLS ( n -- ^n )
   SLOT-BYTES * TABLE @ + CELL-VIEW ;

: DISPATCH ( n -- ^[ -- ] )
   SLOT-CELLS DISPATCH-OFF + >DISPATCH-CELL ;

: ENTRY-CELL ( n -- ^n ) SLOT-CELLS ENTRY-OFF + ;
: FAULTS ( n -- ^n ) SLOT-CELLS FAULT-OFF + ;
: FALLBACKS ( n -- ^n ) SLOT-CELLS FALLBACK-OFF + ;
: FFALLBACKS ( n -- ^r ) SLOT-CELLS FFALLBACK-OFF + >FLOAT-CELL ;

: ALIGNED-TABLE ( n -- ^u8 ) {: size:n :}
   align
   here BYTE-VIEW {: start:^ :}
   size allot
   start ;

\ Once the new table is published, old slots are unreachable; zero them, so a
\ build relocates a still-declared old slot to 0.
: RETIRE-TABLE ( ^u8 n -- ) {: old:^ cap:n :}
   cap 0= if exit then
   cap SLOT-BYTES * CELL / 0 ?do 0 old i cells + CELL-VIEW ! loop ;

: GROW ( -- )
   TABLE @ {: old:^ :}
   CAP @ {: oldcap:n :}
   oldcap dup 0= if drop 1 else 2 * then {: next:n :}
   next SLOT-BYTES * ALIGNED-TABLE {: grown:^ :}
   \ No rollback cuts a grown table.
   DATA-FLOOR:RAISE
   SLOTS @ 0 > if
      old grown SLOTS @ SLOT-BYTES * BYTE-COPY
      SLOTS @ 0 ?do
         i DISPATCH @ grown i SLOT-BYTES * + CELL-VIEW >DISPATCH-CELL xt!
         i ENTRY-CELL @ dup 0<> if
            >ENTRY-XT grown i SLOT-BYTES * + ENTRY-OFF + CELL-VIEW
            >DISPATCH-CELL xt!
         else drop then
      loop
   then
   grown TABLE !
   next CAP !
   grown FFI:>CELL data-base CB-XTS + atomic!
   old oldcap RETIRE-TABLE ;

\ The live marshal frame of the innermost callback on this region. The frame
\ words run only inside a callback, on the places its declaration admits;
\ nothing checks either.
: FRAME ( -- n )
   data-base CB-FRAME + @ ;

\ The cell of the argument at place at: register at of the file off bytes into
\ the frame, or, at negative, byte -1-at of C's stack arguments.
: ARG-CELL ( n n -- n ) {: at:n off:n :}
   at 0< if FRAME CB-FRAME-STACK + N>CELLS @  at 1+ negate +  exit then
   FRAME off + at cells + ;

public

: ARG@ ( n -- n ) 0 ARG-CELL N>CELLS @ ;

: I32-ARG@ ( n -- n )
   ARG@ $FFFFFFFF and dup $80000000 and 0 <> if $FFFFFFFF00000000 or then ;

: U32-ARG@ ( n -- n )
   ARG@ $FFFFFFFF and ;

: PTR-ARG@ ( n -- ^u8 )
   ARG@ N>BYTES ;

: FARG@ ( n -- r ) CB-FRAME-FLOATS ARG-CELL N>FLOATS @ ;

: RESULT! ( n -- )
   FRAME N>CELLS ! ;

: FRESULT! ( r -- )
   FRAME CB-FRAME-FLOATS + N>FLOATS ! ;

private

: SETTLE ( n n n -- ) {: code:n k:n kind:n :}
   code 0= if exit then
   code k FAULTS !
   kind R-FLOAT = if k FFALLBACKS @ FRESULT! exit then
   kind R-VALUE = if k FALLBACKS @ RESULT! then ;

public

: RUN ( [ -- ] n n -- ) {: q k:n kind:n :}
   q catch k kind SETTLE ;

\ A body cell nobody stored into holds zero, which the typed fetch would hand
\ to execute. The dispatch asks first, reading the same cell as a number, and
\ inside its catch: the call is a fault, and C gets the declared fallback.
: BODY-CHECK ( ^a -- )
   BYTE-VIEW CELL-VIEW @ 0= if E-FFI-CALLBACK-STATE throw then ;

: INSTALL ( [ -- ] n -- ) {: q k:n :}
   q k DISPATCH xt! ;

: ENTRY-ADDRESS ( n -- n ) {: k:n :}
   k ENTRY-CELL @ ;

: INSTALL-ENTRY ( n n -- ) {: addr:n k:n :}
   addr >ENTRY-XT k ENTRY-CELL >DISPATCH-CELL xt! ;

: DESCRIPTOR ( n -- callback ) {: k:n :}
   k >CALLBACK ;

\ The callbacks declared so far: their slots run from 0 to DECLARED - 1.
: DECLARED ( -- n ) SLOTS @ ;

\ Publishes the dispatch table into the main region and binds the slot before
\ answering the stub's address.
: ENTRY ( callback n -- n ) {: cb ctx:n :}
   cb CALLBACK>N {: k:n :}
   TABLE @ FFI:>CELL MAIN-BASE CB-XTS + atomic!
   ctx k TASK:CONTEXT-BIND
   k ENTRY-CELL @ ;

: UNBIND ( callback -- )
   CALLBACK>N TASK:CONTEXT-UNBIND ;

: FAULT@ ( callback -- n )
   CALLBACK>N FAULTS @ ;

: CLEAR ( callback -- )
   CALLBACK>N 0 swap FAULTS ! ;

private

CODEGEN:BUFFER NAME
CODEGEN:BUFFER WORD-NAME             \ NAME and a suffix
CODEGEN:BUFFER ROW-TEXT              \ the body's row

0 constant BY-N
1 constant BY-I32
2 constant BY-U32
3 constant BY-PTR
4 constant BY-R
5 constant BY-STR                    \ a str's pointer; BY-LEN reads its length
6 constant BY-LEN

\ The argument reads, in order: each one's reader (BY-*) and C size, a byte
\ each.
CODEGEN:BUFFER READS

variable RES-KIND
variable FB-SET
variable FB-VALUE
TYPED-VARIABLE FFB-VALUE r
variable OPEN
variable NATIVE-SHAPE

\ A message that ends quoting the token the user wrote.
: TOKEN-REJECT ( str str str -- )
   {: m:str t:str h:str :}
   FFI:SYNTAX-OPEN  m REJECTION:EMIT-STR
   s" '" REJECTION:EMIT-STR  t REJECTION:EMIT-STR
   s" '" REJECTION:EMIT-STR  h FFI:HELP-STOP ;

\ The next token src gives. Its bytes stay where the source holds them while
\ the declaration is read, so it lives on the stack.
: TOK@ ( [ -- str ] -- str )
   execute {: s:str :}
   s STR:LEN 0= if
      s" the text ends inside the callback declaration"
      s" complete it: CALLBACK: NAME ( in -- out ) clauses ;CALLBACK"
      FFI:SYNTAX-REJECT
   then
   s ;

\ A ':' at either end of the name, with nothing on one side.
: EDGE-COLON? ( str -- bool ) {: s:str :}
   s STR:DATA c@ [char] : =  s STR:DATA s STR:LEN + 1 - c@ [char] : = or ;

: COLON-HELP$ ( -- str )
   s" name it NAME, or PACKAGE:NAME for a word in package PACKAGE" ;

\ The name's words are NAME, NAME-BODY and the like: one ':' between a
\ package and a word makes them the package's; any other ':' names nothing.
: NAME! ( str -- ) {: s:str :}
   s [char] : STR:COUNT-CHAR 1 > if
      s" more than one ':' in callback name " s COLON-HELP$
      TOKEN-REJECT
   then
   s EDGE-COLON? if
      s" an empty package or word beside ':' in callback name " s
      COLON-HELP$ TOKEN-REJECT
   then
   NAME CODEGEN:RESET
   s NAME CODEGEN:APPEND-STRING ;

: NAME$ ( -- str )
   NAME CODEGEN:CONTENTS ;

: NAME+ ( str -- str ) {: s:str :}
   WORD-NAME CODEGEN:RESET
   NAME$ WORD-NAME CODEGEN:APPEND-STRING
   s WORD-NAME CODEGEN:APPEND-STRING
   WORD-NAME CODEGEN:CONTENTS ;

: ARG+ ( n str -- )
   {: by:n s:str :}
   by READS CODEGEN:APPEND-BYTE
   s FFI:TYPE-SIZE READS CODEGEN:APPEND-BYTE ;
: READ-COUNT ( -- n ) READS CODEGEN:CONTENTS STR:LEN 2 / ;
: READ-BYTE ( n -- n ) READS CODEGEN:CONTENTS STR:DATA + c@ ;
: READ-BY ( n -- n ) 2 * READ-BYTE ;
: READ-SIZE ( n -- n ) 2 * 1+ READ-BYTE ;

: IN-TOKEN ( str -- )
   {: s:str :}
   s s" n" STR:= if BY-N s ARG+ exit then
   s s" i32" STR:= if BY-I32 s ARG+ exit then
   s s" u32" STR:= if BY-U32 s ARG+ exit then
   s s" str" STR:= if BY-STR s ARG+ BY-LEN s ARG+ exit then
   s STR:DATA s STR:LEN 1 min >str s" ^" STR:= if
      s s" ^u8" STR:= 0= if
         s" expected u8 after ^, found " s STR:DATA 1 + s STR:LEN 1 - >str
         s" a pointer argument is ^u8" TOKEN-REJECT
      then
      BY-PTR s ARG+ exit
   then
   s s" r" STR:= if BY-R s ARG+ exit then
   s" unknown argument type " s
   s" an argument is n, i32, u32, r, str or ^u8" TOKEN-REJECT ;

: OUT-TOKEN ( str -- )
   {: s:str :}
   RES-KIND @ R-NONE <> if
      s" a callback has at most one result"
      s" keep one result after --: n, i32, u32 or r"
      FFI:SYNTAX-REJECT
   then
   s s" r" STR:= if R-FLOAT RES-KIND ! exit then
   s s" n" STR:= s s" i32" STR:= or s s" u32" STR:= or if
      R-VALUE RES-KIND ! exit
   then
   s" unknown result type " s
   s" a result is n, i32, u32 or r; no result is nothing after --"
   TOKEN-REJECT ;

\ One input token: true at the -- that ends the inputs.
: INPUT? ( [ -- str ] -- bool )
   TOK@ {: s:str :}
   s s" --" STR:= if true exit then
   s s" )" STR:= if
      s" expected '--' before ')'"
      s" write the effect as ( in -- out )"
      FFI:SYNTAX-REJECT
   then
   s IN-TOKEN false ;

\ One output token: true at the ) that ends the effect.
: OUTPUT? ( [ -- str ] -- bool )
   TOK@ {: s:str :}
   s s" )" STR:= if true exit then
   s s" --" STR:= if
      s" a second '--' in the effect"
      s" write one -- between the arguments and the result"
      FFI:SYNTAX-REJECT
   then
   s OUT-TOKEN false ;

: INPUTS ( [ -- str ] -- )
   {: src :}
   begin src INPUT? until ;
: OUTPUTS ( [ -- str ] -- )
   {: src :}
   begin src OUTPUT? until ;

: NEXT-SLOT ( -- n )
   SLOTS @ {: k:n :}
   k TASK:DECLARE-CALLBACK
   k CAP @ >= if GROW then
   1 SLOTS +!
   k ;

: BY-KIND ( n -- n ) BY-R = if FFI:K-FLOAT exit then FFI:K-VALUE ;

\ Places the argument reader by reads after i integer, f float and off stack
\ bytes as C does; answers the three past it and its place.
: PLACE ( n n n n n -- n n n n )
   {: i:n f:n off:n by:n size:n :}
   POSITIONAL? if
      i f + FFI:WINDOWS-PLACE {: at:n :}
      by BY-R = if i f 1+ off at exit then
      i 1+ f off at exit
   then
   i f off  by BY-KIND  size  false FFI:PLACE-SCALAR ;

\ Compiles the read of the next argument by reader by, of C size size, after i
\ integer and f float ones and off bytes of C's stack.
: READ-ITEMS ( n n n n n -- n n n )
   {: i:n f:n off:n by:n size:n :}
   i f off by size PLACE {: ni:n nf:n noff:n at:n :}
   at literal
   by BY-R = if postpone FARG@ then
   by BY-N = if postpone ARG@ then
   by BY-I32 = if postpone I32-ARG@ then
   by BY-U32 = if postpone U32-ARG@ then
   by BY-PTR = if postpone PTR-ARG@ then
   by BY-STR = if postpone PTR-ARG@ then
   by BY-LEN = if postpone ARG@  postpone >str then
   ni nf noff ;

: STORE-ITEM ( -- )
   RES-KIND @ R-VALUE = if postpone RESULT! exit then
   RES-KIND @ R-FLOAT = if postpone FRESULT! then ;

\ The word just made: each definer makes one record, none inside a definition.
: LATEST-XT ( -- [ -- ] )
   LATEST MATCH nullable
      none OF s" ffi-callback: no latest record" EXIT-STATUS:INTERNAL die ENDOF
      some OF ENDOF
   ;MATCH XREF-START >ENTRY-XT ;

\ The type of the argument reader BY (BY-*) hands the body.
: ARG-TYPE$ ( n -- str )
   {: by:n :}
   by BY-PTR = if s" ^u8" exit then
   by BY-STR = if s" str" exit then
   by BY-LEN = if s" " exit then
   by BY-R = if s" r" exit then
   s" n" ;

: ROW+ ( str -- )
   dup STR:LEN 0= if drop exit then
   ROW-TEXT CODEGEN:APPEND-STRING  32 ROW-TEXT CODEGEN:APPEND-BYTE ;

\ The body's row: the arguments as it takes them, then its result.
: BODY-ROW ( -- str )
   ROW-TEXT CODEGEN:RESET
   READ-COUNT 0 ?do i READ-BY ARG-TYPE$ ROW+ loop
   s" --" ROW+
   RES-KIND @ R-FLOAT = if s" r" ROW+ then
   RES-KIND @ R-VALUE = if s" n" ROW+ then
   ROW-TEXT CODEGEN:CONTENTS {: s:str :}
   s STR:DATA s STR:LEN 1 - >str ;

0 constant P-BODY
1 constant P-DISPATCH
2 constant P-ENTRY
3 constant P-NAME
4 constant P-COUNT

\ Word P (P-*) a declaration defines: its name and effect row, both held until
\ the next call, and whether it is the typed variable of a quotation of that row.
: PRODUCT ( n -- str str bool ) {: p:n :}
   p P-BODY = if s" -BODY" NAME+ BODY-ROW true exit then
   p P-DISPATCH = if s" -DISPATCH" NAME+ s" --" false exit then
   p P-ENTRY = if s" -ENTRY" NAME+ s" -- n" false exit then
   NAME$ s" -- FFI-CB:callback" false ;

\ A type a row spells. NAMED reads a qualified family as that package's
\ wherever the definer runs; a pointer takes READ-TYPE.
: ROW-TYPE ( str -- EFFECT:type ) {: s:str :}
   s STR:DATA c@ [char] ^ = if s EFFECT:READ-TYPE exit then
   s EFFECT:NAMED ;

\ The row's types from byte at on: inputs until --, outputs after it.
: ROW-ITEMS ( EFFECT:type bool str n -- EFFECT:type )
   {: out:bool s:str at:n :}
   s 32 at STR:SPLIT-NEXT {: p:str next:n more:bool :}
   more 0= if exit then
   p s" --" STR:= if true s next RECURSE exit then
   p ROW-TYPE  out if EFFECT:OUT else EFFECT:IN then
   out s next RECURSE ;

: ROW>EFFECT ( str -- EFFECT:type ) {: s:str :}
   EFFECT:EMPTY false s 0 ROW-ITEMS ;

\ Opens product P: its typed variable, or its definition.
: OPEN-PRODUCT ( n -- )
   PRODUCT {: name:str row:str var:bool :}
   var if name row ROW>EFFECT EFFECT:VARIABLE-OF exit then
   name row ROW>EFFECT define-word ;

\ NAME-DISPATCH ( -- ): [: NAME-BODY BODY-CHECK <reads> NAME-BODY @ execute
\ <store> ;] k kind RUN
: DISPATCH-WORD ( [ -- ] n -- ) {: body k:n :}
   P-DISPATCH OPEN-PRODUCT
   s" [:" EFFECT:KEYWORD
   body compile,  postpone BODY-CHECK
   0 0 0 READ-COUNT 0 ?do i READ-BY i READ-SIZE READ-ITEMS loop drop 2drop
   body compile,  postpone @  postpone execute
   STORE-ITEM
   s" ;]" EFFECT:KEYWORD
   k literal  RES-KIND @ literal  postpone RUN  postpone ; ;

\ The accessor's ordinary native emission carries an anonymous C entry after
\ its Habu return. The native compiler publishes both as one owned record; only
\ the entry is handed to C, while the accessor can read its relocated
\ descriptor address.
: EMIT ( n -- ) {: k:n :}
   P-BODY OPEN-PRODUCT
   LATEST-XT k DISPATCH-WORD
   LATEST-XT k INSTALL
   NATIVE-SHAPE @ dup 0 < if drop k FFI:CALLBACK-ENTRY else 0 then ARM-STUB
   P-ENTRY OPEN-PRODUCT
   k literal  postpone ENTRY-ADDRESS  postpone ;
   STUB-ENTRY k INSTALL-ENTRY
   P-NAME OPEN-PRODUCT
   k literal  postpone DESCRIPTOR  postpone ; ;

\ A rejection between the two keywords abandons the declaration, so nothing
\ is left open for the next one.
: REJECT ( str str -- )
   OPEN @ 0 <> if CLOSED then
   0 OPEN !  FFI:SYNTAX-REJECT ;

\ The loader runs this on a declaration still open when its file ends.
: DISCARD ( -- )
   0 OPEN ! ;

: FALLBACK-REJECT ( -- )
   s" a fallback outside a callback declaration"
   s" write it between CALLBACK: NAME ( in -- out ) and ;CALLBACK" REJECT ;

public

\ Runs put on each word a declaration defines, as PRODUCT answers it.
: PRODUCTS ( [ str str bool -- ] -- ) {: put :}
   P-COUNT 0 ?do i PRODUCT put execute loop ;

\ Reads NAME ( in -- out ) from the tokens src gives and answers the name as
\ src gave it.
: READ-CALLBACK ( [ -- str ] -- str ) {: src :}
   R-NONE RES-KIND !  READS CODEGEN:RESET
   \ A name may sit on a later line, so only '(' says it is missing.
   src TOK@ dup s" (" STR:= if
      s" expected a callback name, found " s" ("
      s" write CALLBACK: NAME ( in -- out )" TOKEN-REJECT
   then
   dup NAME! {: na:str :}
   src TOK@ {: s:str :}
   s s" (" STR:= 0= if
      s" expected '(' after the callback name, found " s
      s" write CALLBACK: NAME ( in -- out )" TOKEN-REJECT
   then
   src INPUTS
   src OUTPUTS
   na ;

: OPEN-CALLBACK ( -- )
   SRCLOC:TOKEN$ >str {: t:str :}
   \ An open declaration is rejected before this one's name is read or claimed.
   t [: ;] NESTED-REJECT
   0 FB-SET ! -1 NATIVE-SHAPE !
   [: parse-name ;] READ-CALLBACK {: na:str :}
   SRCLOC:TOKEN$ >str {: e:str :}
   \ A claim is rejected at the name, whose words it claims: the name itself first.
   na STR:DATA na STR:LEN SRCLOC:TOKEN!
   na na LBUF:CLAIM-NAME
   [: drop drop na LBUF:CLAIM-NAME ;] PRODUCTS
   e STR:DATA e STR:LEN SRCLOC:TOKEN!
   1 OPEN !
   t s" ;CALLBACK" ['] DISCARD OPENED ;

: SET-FALLBACK ( n -- ) {: v:n :}
   OPEN @ 0= if FALLBACK-REJECT then
   RES-KIND @ R-VALUE <> if
      s" FALLBACK needs an n, i32 or u32 result"
      s" an r result takes FFALLBACK; no result takes no fallback" REJECT
   then
   v FB-VALUE ! 1 FB-SET ! ;

: SET-FFALLBACK ( r -- ) {: v:r :}
   OPEN @ 0= if FALLBACK-REJECT then
   RES-KIND @ R-FLOAT <> if
      s" FFALLBACK needs an r result"
      s" an integer result takes FALLBACK; no result takes no fallback" REJECT
   then
   v FFB-VALUE ! 1 FB-SET ! ;

\ Explicit fixed shapes, with no arbitrary native function address input.
: SET-NATIVE-BLOCK ( n -- ) {: shape:n :}
   OPEN @ 0= if FALLBACK-REJECT then
   HB-TARGET-ARM64? HB-TARGET-IOS? HB-TARGET-MACOS? or and 0= if
      s" native block entry requires Apple ARM64" s" use normal CALLBACK: on other targets" REJECT then
   shape 0 < shape NCBSTUB:BLOCK-DISPOSE > or RES-KIND @ R-NONE <> or if
      s" unsupported native block shape" s" use one of the four void native block shapes" REJECT then
   shape NCBSTUB:BLOCK-FORWARD = if 3 else
      shape NCBSTUB:BLOCK-DISPOSE = if 1 else 2 then then READ-COUNT <> if
      s" native block declaration has wrong argument count" s" no-op/copy: two cells; forward: three; dispose: one" REJECT then
   READ-COUNT 0 ?do i READ-BY BY-N <> if
      s" native block declaration expects cells" s" use n for each ABI parameter" REJECT then loop
   shape NATIVE-SHAPE ! ;

: CLOSE-CALLBACK ( -- )
   OPEN @ 0= if
      s" ;CALLBACK with no callback declaration open"
      s" open one with CALLBACK: NAME ( in -- out )"
      FFI:SYNTAX-REJECT
   then
   0 OPEN !  CLOSED
   RES-KIND @ R-NONE <> FB-SET @ 0= and if
      s" a callback with a result needs a fallback"
      s" write n FALLBACK (r: r FFALLBACK) before ;CALLBACK"
      FFI:SYNTAX-REJECT
   then
   NEXT-SLOT {: k:n :}
   FB-VALUE @ k FALLBACKS !
   FFB-VALUE @ k FFALLBACKS !
   0 k FAULTS !
   k EMIT ;

global

: CALLBACK: ( -- )
   OPEN-CALLBACK ;
INTRINSIC-TOP-ONLY INTRINSIC

: FALLBACK ( n -- )
   SET-FALLBACK ;

: FFALLBACK ( r -- )
   SET-FFALLBACK ;

: NATIVE-BLOCK ( n -- ) SET-NATIVE-BLOCK ;

: ;CALLBACK ( -- )
   CLOSE-CALLBACK ;
INTRINSIC-TOP-ONLY INTRINSIC

;package
