\ filter.f - FILTER-PATHS, the property paths a $filter value names; part of
\ package ODATA (src/lib/odata.f), which states the contract.
\ The lexer reads one token at a time, each word answering the index after
\ what it read. The scopes hold an entry for each open parenthesis, ended by
\ `(`: empty for a plain one, `v:path` for a lambda's, path the lambda's
\ own, already resolved. A path's first segment is looked up from the
\ newest entry down, comparing only variables, and a path is resolved at
\ the text's end, given to the quotation when it is still a path, then cut
\ off.

require src/lib/string.f
require src/lib/vector.f
require src/lib/heap.f
require src/lib/reason.f
require src/lib/odata/metadata.f

package ODATA
private

\ The byte at index i, -1 at the end of the text.
: BYTE-AT ( str n -- n ) {: t:str i:n :}
   i t STR:LEN < if t STR:DATA i + c@ else -1 then ;

: BLANK? ( n -- bool ) dup 32 = swap 9 = or ;

: NAME-START? ( n -- bool )
   dup 0 < over STR:DIGIT? or if drop false exit then NAME-BYTE? ;

: SEGMENT-BYTE? ( n -- bool )
   dup 0 < if drop false exit then
   dup [char] . = if drop true exit then NAME-BYTE? ;

\ Digits, letters, `.`, `:`, `-` and `+`: a number with a V2 suffix, or a V4
\ date, time or offset.
: NUMBER-BYTE? ( n -- bool )
   dup 0 < if drop false exit then
   dup STR:ALNUM? if drop true exit then
   dup [char] . = over [char] : = or
   over [char] - = or swap [char] + = or ;

\ The index after the bytes from i the predicate takes.
: SKIP ( str n [ n -- bool ] -- n ) {: t:str i:n q :}
   i begin t over BYTE-AT q execute while 1+ repeat ;

: TEXT-AT ( str n n -- str ) {: t:str from:n end:n :}
   t STR:DATA from + end from - >str ;

: TAIL$ ( str n -- str ) {: t:str i:n :}
   t i t STR:LEN TEXT-AT ;

\ The index of the last byte c in the text, -1 for none.
: LAST-AT ( str n -- n ) {: t:str c:n :}
   t STR:LEN begin 1- dup 0 >= while
      t over BYTE-AT c = if exit then
   repeat ;

: FIRST-AT ( str n -- n ) {: t:str c:n :}
   t STR:LEN 0 ?do t i BYTE-AT c = if i unloop exit then loop -1 ;

\ Rejections: OPEN-AT opens one at index i, the caller adds what was expected,
\ then what was found, then FIX-FILTER the fix, which throws.
: OPEN-AT ( n -- )
   REASON:OPEN 1 swap 1+ REASON:AT REASON:EXPECTED ;

: FIX-FILTER ( str -- ) REASON:FIX REASON:APPEND E-FILTER REASON:STOP ;

: FOUND-BYTE ( str n -- ) {: t:str i:n :}
   REASON:FOUND
   i t STR:LEN < if t STR:DATA i + 1 >str QUOTE exit then
   s" the end of the filter" REASON:APPEND ;

: UNTAKEN ( str n -- ) {: t:str i:n :}
   i OPEN-AT s" a name, a literal, `(`, `)` or `,`" REASON:APPEND
   t i FOUND-BYTE s" write the filter in OData's $filter syntax" FIX-FILTER ;

: UNCLOSED-STRING ( str n -- ) {: t:str i:n :}
   i OPEN-AT s" the string to end with `'`" REASON:APPEND
   t t STR:LEN FOUND-BYTE
   s" close the string with `'`, writing a quote in it as `''`" FIX-FILTER ;

: UNMATCHED ( n -- )
   OPEN-AT s" `)` only after its `(`" REASON:APPEND
   REASON:FOUND s" `)` with no `(` open" REASON:APPEND
   s" remove the `)` or add its `(`" FIX-FILTER ;

: UNCLOSED ( str -- ) {: t:str :}
   t STR:LEN OPEN-AT s" `)` to close each `(`" REASON:APPEND
   t t STR:LEN FOUND-BYTE s" add the missing `)`" FIX-FILTER ;

: NOT-PATH ( str -- ) {: name:str :}
   REASON:FOUND name QUOTE
   s" name the property from the set the filter reads" FIX-FILTER ;

: NO-VARIABLE ( str n str -- ) {: t:str i:n what:str :}
   i OPEN-AT what REASON:APPEND t i FOUND-BYTE
   s" write the lambda as `path/any(v:expression)`" FIX-FILTER ;

\ The index after the string whose opening quote is at i; `''` is a quote
\ inside it.
: STRING-END ( str n -- n ) {: t:str i:n :}
   i begin
      t swap 1+ [: dup [char] ' <> swap 0 >= and ;] SKIP
      dup t STR:LEN = if t i UNCLOSED-STRING then
      1+ t over BYTE-AT [char] ' =
   while repeat ;

: NAME-END ( str n -- n ) [: NAME-BYTE? ;] SKIP ;

: PARAMETER-ALIAS ( str n -- ) {: t:str i:n :}
   i OPEN-AT s" a path or a literal" REASON:APPEND
   REASON:FOUND s" the parameter alias " REASON:APPEND
   t i t i 1+ NAME-END TEXT-AT QUOTE
   s" write the alias's value in its place" FIX-FILTER ;

\ The index after the segments joined by `/` from the name start at i.
: TOKEN-END ( str n -- n ) {: t:str i:n :}
   i begin
      t swap [: SEGMENT-BYTE? ;] SKIP {: e:n :}
      e  t e BYTE-AT [char] / =  t e 1+ BYTE-AT NAME-START?  and
   while 1+ repeat ;

: NUMBER? ( str n -- bool ) {: t:str i:n :}
   t i BYTE-AT STR:DIGIT? if true exit then
   t i BYTE-AT [char] - =  t i 1+ BYTE-AT STR:DIGIT?  and ;

: MINUS-INF? ( str n -- bool ) {: t:str i:n :}
   t i BYTE-AT [char] - = 0= if false exit then
   t i 1+ t i 1+ TOKEN-END TEXT-AT s" INF" STR:= ;

: NUMBER-END ( str n -- n ) 1+ [: NUMBER-BYTE? ;] SKIP ;

: GUID-BYTE? ( n n -- bool ) {: c:n k:n :}
   k [char] h = if c STR:HEX-DIGIT? exit then
   c k = ;

\ A V4 GUID, 8-4-4-4-12 hex digits, at the index.
: GUID? ( str n -- bool ) {: t:str at:n :}
   s" hhhhhhhh-hhhh-hhhh-hhhh-hhhhhhhhhhhh" {: pat:str :}
   pat STR:LEN 0 ?do
      t at i + BYTE-AT pat i BYTE-AT GUID-BYTE? 0= if
         false unloop exit
      then
   loop
   t at pat STR:LEN + BYTE-AT SEGMENT-BYTE? 0= ;

\ Whether the word is one of the list's, which are separated by spaces.
: LISTED? ( str str -- bool ) {: s:str list:str :}
   0 begin list 32 rot STR:SPLIT-NEXT while
      swap s STR:= if drop true exit then
   repeat 2drop false ;

: KEYWORD? ( str -- bool ) {: s:str :}
   s s" eq ne gt ge lt le and or not add sub mul div" LISTED?
   s s" divby mod has in null true false INF NaN" LISTED? or ;

\ The length of the path's first segment.
: HEAD-LEN ( str -- n ) {: p:str :}
   p [char] / FIRST-AT dup 0 < if drop p STR:LEN then ;

\ A path, not a keyword or a qualified name, a token of one segment holding
\ `.`.
: PATH? ( str -- bool ) {: p:str :}
   p KEYWORD? if false exit then
   p [char] / FIRST-AT 0 >= if true exit then
   p [char] . FIRST-AT 0 < ;

\ The open parentheses: the text of their entries, and a cell where each
\ entry starts, then one where the entries end.
STRUCTURE scopes
   FIELD text ^VEC:vector<u8>
   FIELD opens ^VEC:vector<n>
;STRUCTURE

: SCOPE-TEXT ( scopes -- ^VEC:vector<u8> ) SCOPES-UNMAKE drop ;

: SCOPE-OPENS ( scopes -- ^VEC:vector<n> ) SCOPES-UNMAKE nip ;

: ENTRIES ( scopes -- n ) SCOPE-OPENS VEC:COUNT 1- ;

: BOUNDARY ( scopes n -- n ) swap SCOPE-OPENS swap VEC:AT @ ;

\ Ends the text's newest entry with `(`.
: OPEN-ENTRY ( scopes -- ) {: s:scopes :}
   s" (" s SCOPE-TEXT VEC:APPEND
   s SCOPE-TEXT VEC:COUNT s SCOPE-OPENS VEC:PUSH ! ;

\ Entry k's bytes before its `(`.
: ENTRY-AT ( scopes n -- str ) {: s:scopes k:n :}
   s SCOPE-TEXT VEC:BYTES  s k BOUNDARY  s k 1+ BOUNDARY 1-  TEXT-AT ;

\ The bytes after the entry's `:` when the variable is the bytes before it.
: BINDS? ( str str -- str bool ) {: e:str name:str :}
   name STR:LEN {: c:n :}
   c e STR:LEN >= if e false exit then
   e c BYTE-AT [char] : <> if e false exit then
   e 0 c TEXT-AT name STR:= 0= if e false exit then
   e c 1+ TAIL$ true ;

\ The path of the newest lambda binding the variable, if any.
: BOUND ( str scopes -- str bool ) {: name:str s:scopes :}
   s ENTRIES begin dup 0 > while
      1- {: k:n :}
      s k ENTRY-AT name BINDS? if true exit then drop
      k
   repeat drop name false ;

\ Appends the path, its first segment replaced by the path its lambda
\ variable stands for when the flag lets it.
: RESOLVE-PATH ( str scopes bool -- ) {: p:str s:scopes bind:bool :}
   p HEAD-LEN {: k:n :}
   s SCOPE-TEXT {: v:^ :}
   bind if
      p 0 k TEXT-AT s BOUND if
         v VEC:APPEND p k TAIL$ v VEC:APPEND exit
      then drop
   then p v VEC:APPEND ;

: GIVE ( str scopes [ str -- ] bool -- ) {: p:str s:scopes q bind:bool :}
   s SCOPE-TEXT {: v:^ :}
   v VEC:COUNT {: n0:n :}
   p s bind RESOLVE-PATH
   v VEC:BYTES n0 TAIL$ {: r:str :}
   r PATH? if r q execute then
   v n0 VEC:RESIZE-N ;

: SKIP-BLANKS ( str n -- n ) [: BLANK? ;] SKIP ;

\ The variable of `v:` after a lambda's `(` at i, and the index after the
\ `:`.
: LAMBDA-VARIABLE ( str n -- str n ) {: t:str i:n :}
   t i 1+ SKIP-BLANKS {: j:n :}
   t j BYTE-AT NAME-START? 0= if t j s" a lambda variable" NO-VARIABLE then
   t j NAME-END {: k:n :}
   t k SKIP-BLANKS {: m:n :}
   t m BYTE-AT [char] : <> if
      t m s" `:` after the lambda variable" NO-VARIABLE
   then
   t j k TEXT-AT m 1+ ;

\ Reads `v:` after a lambda's `(` at i and opens its scope, binding v to the
\ path h; answers the index after the `:`.
: BIND-VARIABLE ( str n str scopes bool -- n )
   {: t:str i:n h:str s:scopes bind:bool :}
   t i LAMBDA-VARIABLE {: name:str next:n :}
   name s SCOPE-TEXT VEC:APPEND  s" :" s SCOPE-TEXT VEC:APPEND
   h s bind RESOLVE-PATH  s OPEN-ENTRY
   next ;

\ Whether the path ends in a lambda operator, `/any` or `/all`.
: LAMBDA? ( str -- bool ) {: p:str :}
   p [char] / LAST-AT {: k:n :}
   k 0 < if false exit then
   p k 1+ TAIL$ {: op:str :}
   op s" any" STR:=  op s" all" STR:=  or ;

\ Gives the lambda's path, before its operator, when it is a path, and opens
\ its scope at the `(` at i.
: LAMBDA ( str n str scopes [ str -- ] bool -- n )
   {: t:str i:n p:str s:scopes q bind:bool :}
   p 0 p [char] / LAST-AT TEXT-AT {: h:str :}
   h s q bind GIVE
   t i h s bind BIND-VARIABLE ;

\ The token p before the `(` at i: a lambda, else a function whose path, the
\ part before its last `/`, is given.
: CALL ( str n str scopes [ str -- ] bool -- n )
   {: t:str i:n p:str s:scopes q bind:bool :}
   p LAMBDA? if t i p s q bind LAMBDA exit then
   p [char] / LAST-AT {: k:n :}
   k 0 >= if p 0 k TEXT-AT {: h:str :} h PATH? if h s q bind GIVE then then
   s OPEN-ENTRY  i 1+ ;

\ The index after `/$count` at e, which ends a path, else e.
: COUNT-END ( str n -- n ) {: t:str e:n :}
   e 7 + t STR:LEN > if e exit then
   t e e 7 + TEXT-AT s" /$count" STR:= 0= if e exit then
   t e 7 + BYTE-AT SEGMENT-BYTE? if e else e 7 + then ;

\ The token of segments from the name start at i: a typed literal's prefix
\ before `'`, a function or lambda before `(`, else a path unless a keyword
\ or a qualified name, `/$count` after it skipped.
: TOKEN ( str n scopes [ str -- ] bool -- n )
   {: t:str i:n s:scopes q bind:bool :}
   t i TOKEN-END {: e:n :}
   t i e TEXT-AT {: p:str :}
   t e BYTE-AT [char] ' = if t e STRING-END exit then
   t e BYTE-AT [char] ( = if t e p s q bind CALL exit then
   p PATH? if p s q bind GIVE  t e COUNT-END exit then
   e ;

\ `$it`, which a path may follow after `/`; any other `$` name is rejected.
: DOLLAR ( str n scopes [ str -- ] -- n ) {: t:str i:n s:scopes q :}
   t i 1+ NAME-END {: e:n :}
   t i e TEXT-AT {: name:str :}
   name s" $it" STR:= 0= if
      i OPEN-AT s" a property path" REASON:APPEND name NOT-PATH
   then
   t e BYTE-AT [char] / =  t e 1+ BYTE-AT NAME-START?  and if
      t e 1+ s q false TOKEN exit
   then e ;

: CLOSE ( str n scopes -- n ) {: t:str i:n s:scopes :}
   s ENTRIES 0= if i UNMATCHED then
   s SCOPE-OPENS dup VEC:COUNT 1- VEC:RESIZE-N
   s SCOPE-TEXT  s s ENTRIES BOUNDARY  VEC:RESIZE-N
   i 1+ ;

\ The token at i that is no name: punctuation, a string, a number, `$it` or
\ the negation `-`.
: OTHER ( str n scopes [ str -- ] -- n ) {: t:str i:n s:scopes q :}
   t i BYTE-AT {: c:n :}
   c [char] ' = if t i STRING-END exit then
   c [char] ( = if s OPEN-ENTRY i 1+ exit then
   c [char] ) = if t i s CLOSE exit then
   c [char] $ = if t i s q DOLLAR exit then
   c [char] @ =  t i 1+ BYTE-AT NAME-START?  and if
      t t i 1+ NAME-END BYTE-AT [char] . <> if t i PARAMETER-ALIAS then
   then
   t i NUMBER? if t i NUMBER-END exit then
   t i MINUS-INF? if i 4 + exit then
   c [char] - = if i 1+ exit then
   t i UNTAKEN ;

: LEX-STEP ( str n scopes [ str -- ] -- n ) {: t:str i:n s:scopes q :}
   t i BYTE-AT {: c:n :}
   c BLANK? c [char] , = or if i 1+ exit then
   c NAME-START? if
      t i GUID? if i 36 + exit then  t i s q true TOKEN exit
   then
   t i s q OTHER ;

: WALK ( str scopes [ str -- ] -- ) {: t:str s:scopes q :}
   0 begin dup t STR:LEN < while t swap s q LEX-STEP repeat drop
   s ENTRIES 0 > if t UNCLOSED then ;

\ WALK with no entry open: the boundary vector holds one cell, zero.
: WALK-IN ( str ^VEC:vector<u8> [ str -- ] -- ) {: t:str v:^ q :}
   HEAP:ALLOCATOR 1 [type] n VEC:NEW {: o:^ :}
   [: t v o SCOPES-MAKE q WALK ;] [: o VEC:DELETE ;] finally ;

public

\ Runs the quotation on each property path the $filter value names.
: FILTER-PATHS ( str [ &str -- ] -- ) {: t:str q :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   [: t v q WALK-IN ;] [: v VEC:DELETE ;] finally ;

;package
