\ lsp-completion.f - textDocument/completion: one item per spelling the checker
\ offered at the cursor (LSP-CHECK:RUN-AT; LSP-CHECK:VERIFY-CANDIDATES$ lines as
\ tools/check-verify-child.f states them), in its order, never incomplete: every
\ spelling that would bind and begins, case-folded, with the token's bytes before
\ the cursor, so the client filters it; the server matches no names.
\ STORAGE CLASS. PROCESS-GLOBAL: the answer belongs to the server's one task.

require src/lib/string.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/adt/option.f
require src/lib/json.f
require tools/check-verify-core.f
require tools/lsp-defs.f
require tools/lsp-line.f
require src/lib/json/value.f
require src/lib/json/write.f

package LSP-COMPLETION
using JSON
using LSP-DEFS

private

TYPED-VARIABLE WORD-B ^VEC:vector<u8> SCRATCH-ONLY \ the line's spelling, decoded,
TYPED-VARIABLE FILE-B ^VEC:vector<u8> SCRATCH-ONLY \ its declaration's file, or none,
variable TARGET-V                        \ and the bytes its declaring token
variable TARGET-END-V                    \ starts and ends at there
TYPED-VARIABLE DETAIL-B ^VEC:vector<u8> SCRATCH-ONLY \ an item's detail
TYPED-VARIABLE OUT ^JSON:writer \ the answer's writer,
variable SHOWN-N                         \ and the items written so far

: WORD$ ( -- str )  WORD-B @ VEC:BYTES ;
: FILE$ ( -- str )  FILE-B @ VEC:BYTES ;
: D+ ( str -- )  DETAIL-B @ VEC:APPEND ;
: DETAIL$ ( -- str )  DETAIL-B @ VEC:BYTES ;

\ The member of this name, decoded; one an item needs nothing of, passed
\ over.
: MEMBER ( JSON:value JSON:value -- )
   {: name v :}
   name s" word" STRING= if v WORD-B @ APPEND-STRING exit then
   name s" file" STRING= if v FILE-B @ APPEND-STRING exit then
   name s" target_start" STRING= if v >N TARGET-V ! exit then
   name s" target_end" STRING= if v >N TARGET-END-V ! then ;

\ The candidate line's members decoded, each once; a member it lacks is empty
\ or 0.
: DECODE ( str -- )
   JSON:PARSE {: v :}
   WORD-B @ 0 VEC:RESIZE
   FILE-B @ 0 VEC:RESIZE
   0 TARGET-V !
   0 TARGET-END-V !
   v [: MEMBER ;] EACH-MEMBER ;

: TARGET-REC ( -- option<n> )
   FILE-B @ VEC:COUNT 0= if OPTION:NONE exit then
   PROBE FILE$ DEFS-GROUP-OF MATCH option
      some OF TARGET-V @ TARGET-END-V @ WORD$ GROUP-REC-NAMED ENDOF
      none OF OPTION:NONE ENDOF
   ;MATCH ;

\ The detail is the record the check retained at a located candidate's declaring
\ token in its file's group (LSP-DEFS:DEFS-GROUP-OF), of the spelling or its
\ qualified tail, else the only one there (LSP-DEFS:GROUP-REC-NAMED), shown on one
\ line as hover does (tools/lsp-hover.f): its declared effect in parentheses, when
\ it declared one, then a comment naming its package, unless global. A candidate
\ with no location (a local, an engine word), no such record, or a global one with
\ no effect, gets none.
: DETAIL ( n -- )
   {: r:n :}
   r REC-EFFECT$ {: e:str :}
   r REC-PACKAGE$ {: p:str :}
   e STR:LEN p STR:LEN or 0= if exit then
   DETAIL-B @ 0 VEC:RESIZE
   e STR:LEN 0 > if s" ( " D+ e D+ s"  )" D+ then
   p STR:LEN 0 > if
      e STR:LEN 0 > if s"  " D+ then
      s" \ package " D+ p D+

   then
   OUT @ WRITE-COMMA s" detail" DETAIL$ WRITE-FIELD-S drop ;

: ITEM ( str -- )
   DECODE
   OUT @
   SHOWN-N @ 0 > if WRITE-COMMA then
   WRITE-OBJECT-START
   s" label" WORD$ WRITE-FIELD-S drop
   TARGET-REC MATCH option
      some OF DETAIL ENDOF
      none OF ENDOF
   ;MATCH
   OUT @ WRITE-OBJECT-END drop
   1 SHOWN-N +! ;

public

\ Readies the answer's storage, before any completion.
: PREPARE ( -- )
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW WORD-B !
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW FILE-B !
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW DETAIL-B ! ;

\ The definitions the cursor's check read are the store's probe while the items
\ are written: the document's own stay its last check's.
: ANSWER ( ^JSON:writer -- ^JSON:writer )
   {: w :}
   w OUT !
   0 SHOWN-N !
   s" " LSP-CHECK:VERIFY-DEFS$ s" " s" " PROBE true false DEFS-KEEP
   w WRITE-OBJECT-START
   s" isIncomplete" false WRITE-FIELD-BOOL WRITE-COMMA
   s" items" WRITE-KEY WRITE-ARRAY-START drop
   LSP-CHECK:VERIFY-CANDIDATES$ [: ITEM ;] LSP-LINE:EACH-LINE
   PROBE DEFS-DROP
   w WRITE-ARRAY-END WRITE-OBJECT-END ;

;using
;using
;package
