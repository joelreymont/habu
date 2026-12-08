\ lsp-source-index.f - locate an image word in current engine source. The verifier
\ child scans the supplied bytes (LSP-CHECK:INDEX-BYTES) and returns surviving
\ declaration identities; this file matches them to the path and name span
\ ENGINE-ORIGIN:TARGET gives an engine word, and reads the file's current text, an
\ open document's first (tools/lsp-definition.f). Primitives come from PRIM-SOURCE.

require src/lib/string.f
require src/lib/string-option.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/json.f
require src/habu/engine-origin.f
require src/habu/verify-source.f
require tools/check-verify-core.f
require src/lib/json/read.f

package SOURCE-INDEX
private

60000 constant INDEX-MS

TYPED-VARIABLE JSON-ST JSON:cursor
TYPED-VARIABLE ID-PKG nullable<VEC:vector<u8>> SCRATCH-ONLY
TYPED-VARIABLE ID-TAIL nullable<VEC:vector<u8>> SCRATCH-ONLY
variable ID-VIS
TYPED-VARIABLE DECL-PKG nullable<VEC:vector<u8>> SCRATCH-ONLY
TYPED-VARIABLE DECL-TAIL nullable<VEC:vector<u8>> SCRATCH-ONLY
variable DECL-VIS
variable DECL-START
variable DECL-END
variable DECL-FIELDS
variable MODE                          \ 0: locate a symbol, 1: select at byte
variable CURSOR
variable COUNT
variable START
variable END
variable RESULT-SYM

: MADE ( ^nullable<VEC:vector<u8>> -- ^VEC:vector<u8> )
   {: c:^ :}
   c @ MATCH nullable
      none OF HEAP:ALLOCATOR 0 [type] u8 VEC:NEW dup NULLABLE:SOME c ! ENDOF
      some OF ENDOF
   ;MATCH ;

: ID! ( str str n -- )
   {: pkg:str tail:str vis:n :}
   ID-PKG MADE {: p:^ :}
   ID-TAIL MADE {: t:^ :}
   p 0 VEC:RESIZE  pkg p VEC:APPEND
   t 0 VEC:RESIZE  tail t VEC:APPEND
   vis ID-VIS ! ;

: ID=? ( str str n -- bool )
   {: pkg:str tail:str vis:n :}
   vis ID-VIS @ =
   pkg ID-PKG MADE VEC:BYTES STR:= and
   tail ID-TAIL MADE VEC:BYTES STR:= and ;

: VISIBILITY ( JSON:reader -- JSON:reader )
   s" global" JSON:READ-STR-EQ? if SYM-GLOBAL DECL-VIS ! exit then
   s" private" JSON:READ-STR-EQ? if SYM-PRIVATE DECL-VIS ! exit then
   s" public" JSON:READ-STR-EQ? if SYM-PUBLIC DECL-VIS ! then ;

: MEMBER ( JSON:reader -- JSON:reader )
   s" package" JSON:READ-STR-EQ? if
      JSON:READ-NEXT drop DECL-PKG MADE JSON:READ-STR drop 1 DECL-FIELDS +! exit
   then
   s" decl_name" JSON:READ-STR-EQ? if
      JSON:READ-NEXT drop DECL-TAIL MADE JSON:READ-STR drop 2 DECL-FIELDS +! exit
   then
   s" visibility" JSON:READ-STR-EQ? if
      JSON:READ-NEXT drop VISIBILITY 4 DECL-FIELDS +! exit
   then
   s" byte_start" JSON:READ-STR-EQ? if
      JSON:READ-NEXT drop JSON:READ-INT DECL-START ! 8 DECL-FIELDS +! exit
   then
   s" byte_end" JSON:READ-STR-EQ? if
      JSON:READ-NEXT drop JSON:READ-INT DECL-END ! 16 DECL-FIELDS +! exit
   then
   JSON:READ-NEXT drop JSON:READ-SKIP-VALUE ;

: DECODE ( str -- bool )
   {: s:str :}
   DECL-PKG MADE 0 VEC:RESIZE  DECL-TAIL MADE 0 VEC:RESIZE
   -1 DECL-VIS !  0 DECL-START !  0 DECL-END !  0 DECL-FIELDS !
   JSON-ST s JSON:READ-INIT
   JSON:READ-NEXT drop
   begin JSON:READ-NEXT JSON:T-KEY = while MEMBER repeat
   JSON:READ-CLOSE
   DECL-FIELDS @ 31 = DECL-VIS @ 0 >= and
   DECL-TAIL MADE VEC:COUNT 0 > and DECL-START @ 0 >= and
   DECL-END @ DECL-START @ > and ;

: DECL-ID ( -- str str n )
   DECL-PKG MADE VEC:BYTES DECL-TAIL MADE VEC:BYTES DECL-VIS @ ;

: DECL-SELECT ( -- )
   MODE @ 0= if
      DECL-ID ID=? if
         1 COUNT +!
         DECL-START @ START !  DECL-END @ END !
      then
      exit
   then
   CURSOR @ DECL-START @ >= CURSOR @ DECL-END @ < and if
      1 COUNT +!
      DECL-ID ID!
   then ;

: LINE ( str -- )
   DECODE if DECL-SELECT then ;

: LINES ( -- )
   LSP-CHECK:VERIFY-INDEX$ {: s:str :}
   0 begin dup s STR:LEN < while
      {: at:n :}
      s STR:DATA at + s STR:LEN at - >str 10 STR:INDEX-OF MATCH option
         some OF IDX>N ENDOF
         none OF s STR:LEN at - ENDOF
      ;MATCH {: len:n :}
      s STR:DATA at + len >str LINE
      at len + 1+
   repeat drop ;

: SCAN ( str str -- )
   0 COUNT !
   INDEX-MS >MS
   LSP-CHECK:INDEX-BYTES MATCH LSP-CHECK:verdict
      verified OF LINES ENDOF
      rejected OF LINES ENDOF
      engine-provided OF ENDOF
      held OF ENDOF
      incomplete OF drop ENDOF
      deferred OF ENDOF
   ;MATCH ;

\ The path must be in the image's own source tree; return its relative part.
: RELATIVE ( str -- str bool )
   {: path:str :}
   SOURCE-ROOT:ENGINE$ {: root:str :}
   path STR:LEN root STR:LEN 1+ <= if s" " false exit then
   path STR:DATA root STR:LEN >str root STR:= 0= if s" " false exit then
   path STR:DATA root STR:LEN + c@ 47 <> if s" " false exit then
   path STR:DATA root STR:LEN 1+ + path STR:LEN root STR:LEN 1+ - >str true ;

: MATCH-ORIGIN ( n -- )
   {: sym:n :}
   sym VERIFY:SYM-IDENTITY ID=? if
      1 COUNT +!  sym RESULT-SYM !
   then ;

public

\ A declaration matches when its canonical package, tail and visibility equal the
\ image symbol's; a cursor selects a symbol only when exactly one live origin in
\ the file has that identity. A rejected scan keeps the declarations it accepted; a
\ deferred, held, engine-provided or incomplete scan gives no Location, even for
\ declarations reported before the stop. The scan defers a whole file at a
\ dictionary call (a loader, `undefine`, a replaceable library definer), whose
\ execution could change any binding, and at a trusted does> definition, whose
\ clause body the scanner skips; structural native declarations and literal
\ openers still scan. A prefix file with a top-level dictionary call has no
\ source locations.
: TARGET-IN ( n str str -- n n bool )
   {: sym:n path:str src:str :}
   sym ENGINE-ORIGIN:TARGET
   {: rel:str old:n old-end:n name:str live:bool :}
   live 0= if 0 0 false exit then
   path RELATIVE {: got:str in-root:bool :}
   in-root 0= if 0 0 false exit then
   got rel STR:= 0= if 0 0 false exit then
   sym VERIFY:SYM-IDENTITY ID!
   0 MODE !
   src path SCAN
   COUNT @ 1 = if START @ END @ true else 0 0 false then ;

: SYMBOL-IN ( str n str -- n bool )
   {: path:str byte:n src:str :}
   path RELATIVE {: rel:str in-root:bool :}
   in-root 0= if 0 false exit then
   1 MODE !  byte CURSOR !
   src path SCAN
   COUNT @ 1 <> if 0 false exit then
   0 COUNT !
   rel ['] MATCH-ORIGIN ENGINE-ORIGIN:EACH-IN
   COUNT @ 1 = if RESULT-SYM @ true else 0 false then ;

;package
