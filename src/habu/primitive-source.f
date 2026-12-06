\ primitive-source.f - locate engine primitive names in the raw source of the
\ specification the running checker retained. The lexer keeps registry entries
\ whole, so the name is read from each entry's header after matching the ordered
\ source entries to PRIM-SPEC's kind, package and name.

require src/habu/prims.f
require src/lib/source-lex.f
require src/lib/string.f

package PRIM-SOURCE

private

65536 constant READ-STEP
create PATH PATH-CAP 1+ allot
variable PATH-U
create ZPATH PATH-CAP 1+ allot
DYNAMIC-BUFFER SOURCE-B u8
variable SOURCE-U
DYNAMIC-BUFFER STARTS n
DYNAMIC-BUFFER ENDS n
variable ENTRY
variable READY
variable VALID

: PATH$ ( -- str ) PATH PATH-U @ >str ;

: ENGINE-PATH ( -- bool )
   0 PATH-U !
   SOURCE-ROOT:ENGINE$ {: root:str :}
   s" /src/habu/prims.f" {: tail:str :}
   root STR:LEN tail STR:LEN + PATH-CAP > if false exit then
   root STR:DATA PATH root STR:LEN BYTE-COPY
   tail STR:DATA PATH root STR:LEN + tail STR:LEN BYTE-COPY
   root STR:LEN tail STR:LEN + PATH-U !
   true ;

: READ-BODY ( n -- bool )
   {: fd:n :}
   0 SOURCE-U !
   begin
      SOURCE-U @ READ-STEP + SOURCE-B-RESERVE
      fd SOURCE-U @ SOURCE-B READ-STEP >span read {: got:n :}
      got 0 < if false exit then
      got 0= if true exit then
      got SOURCE-U +!
   again ;

: READ-FILE ( str -- bool )
   {: path:str :}
   path STR:LEN 0 <= path STR:LEN PATH-CAP > or if false exit then
   path ZPATH PATH-CAP 1+ PATHZ
   ZPATH open-rd {: fd:n :}
   fd 0 < if false exit then
   fd READ-BODY {: read-ok:bool :}
   fd close
   read-ok ;

: FIELD ( str n -- n n )
   {: s:str from:n :}
   from
   begin dup s STR:LEN < if s STR:DATA over + c@ LINT-LEX:ENGINE-DELIM? else false then while 1+ repeat
   dup {: start:n :}
   begin dup s STR:LEN < if s STR:DATA over + c@ LINT-LEX:ENGINE-DELIM? 0= else false then while 1+ repeat
   start swap ;

: SPEC-NEXT ( n -- n )
   begin dup PRIM-SPEC:COUNT < while
      dup PRIM-SPEC:KIND@ {: kind:n :}
      kind PRIM-SPEC:K-PRIM = kind PRIM-SPEC:K-PKG-PRIVATE = or
      kind PRIM-SPEC:K-ELAB = or if exit then
      1+
   repeat ;

: MATCH-NAME ( n n n -- bool )
   {: token:n entry:n after:n :}
   token LINT-LEX:TOKEN {: s:str :}
   s after FIELD {: name:n name-end:n :}
   name-end name <= if false exit then
   s STR:DATA name + name-end name - >str entry PRIM-SPEC:NAME$ STR:= 0= if false exit then
   token LINT-LEX:BYTE@ name + entry STARTS !
   token LINT-LEX:BYTE@ name-end + entry ENDS !
   true ;

: MATCH-ENTRY ( n n -- bool )
   {: token:n entry:n :}
   token LINT-LEX:TOKEN {: s:str :}
   s 0 FIELD {: opener:n after:n :}
   after opener <= if false exit then
   s STR:DATA opener + after opener - >str {: op:str :}
   entry PRIM-SPEC:KIND@ {: kind:n :}
   kind PRIM-SPEC:K-PRIM = if
      op s" EPRIM:" STR:=CI 0= if false exit then
      token entry after MATCH-NAME exit
   then
   kind PRIM-SPEC:K-PKG-PRIVATE <> if false exit then
   op s" EPPRIM:" STR:=CI 0= if false exit then
   s after FIELD {: pkg:n pkg-end:n :}
   s STR:DATA pkg + pkg-end pkg - >str entry PRIM-SPEC:PKG$ STR:= 0= if false exit then
   token entry pkg-end MATCH-NAME ;

: MATCH-ELAB ( n n -- bool )
   {: token:n entry:n :}
   entry PRIM-SPEC:KIND@ PRIM-SPEC:K-ELAB <> if false exit then
   token 1+ LINT-LEX:COUNT >= if false exit then
   token 1+ LINT-LEX:KIND@ LINT-LEX:WORD <> if false exit then
   token 1+ LINT-LEX:TOKEN entry PRIM-SPEC:NAME$ STR:= 0= if false exit then
   token 1+ LINT-LEX:BYTE@ {: start:n :}
   token 1+ LINT-LEX:TOKEN STR:LEN start + {: end:n :}
   start entry STARTS !
   end entry ENDS !
   true ;

: SCAN-IN ( str -- bool )
   LINT-LEX:SOURCE
   LINT-LEX:ERROR? if false exit then
   PRIM-SPEC:COUNT STARTS-RESERVE
   PRIM-SPEC:COUNT ENDS-RESERVE
   PRIM-SPEC:COUNT 0 ?do 0 i STARTS ! 0 i ENDS ! loop
   0 ENTRY !
   LINT-LEX:COUNT 0 ?do
      i LINT-LEX:KIND@ LINT-LEX:REGISTRY = if
         ENTRY @ SPEC-NEXT {: entry:n :}
         entry PRIM-SPEC:COUNT >= if false unloop exit then
         i entry MATCH-ENTRY 0= if false unloop exit then
         entry 1+ ENTRY !
      else
         ENTRY @ 0 > if
            i LINT-LEX:TOKEN s" ELAB:" STR:=CI if
               ENTRY @ SPEC-NEXT {: entry:n :}
               entry PRIM-SPEC:COUNT >= if false unloop exit then
               i entry MATCH-ELAB 0= if false unloop exit then
               entry 1+ ENTRY !
            then
         then
      then
   loop
   ENTRY @ SPEC-NEXT PRIM-SPEC:COUNT = ;

: AT ( n -- n n bool )
   {: entry:n :}
   entry 0 < entry PRIM-SPEC:COUNT >= or if 0 0 false exit then
   entry STARTS @ entry ENDS @ {: start:n end:n :}
   start end end start > ;

: CANON-ENTRY ( n -- n )
   {: entry:n :}
   entry PRIM-SPEC:PKG$ {: pkg:str :}
   entry PRIM-SPEC:NAME$ {: name:str :}
   entry 0 ?do
      i PRIM-SPEC:KIND@ {: kind:n :}
      kind PRIM-SPEC:K-PRIM = kind PRIM-SPEC:K-PKG-PRIVATE = or
      kind PRIM-SPEC:K-ELAB = or if
         i PRIM-SPEC:PKG$ pkg STR:=CI
         i PRIM-SPEC:NAME$ name STR:=CI and if i unloop exit then
      then
   loop
   entry ;

public

\ The bytes are borrowed until another read through this package.
: FILE-BYTES ( str -- str bool )
   READ-FILE if 0 SOURCE-B SOURCE-U @ >str true exit then
   NULL$ false ;

: ENGINE-PATH$ ( -- str bool )
   ENGINE-PATH
   PATH$ swap ;

\ Match the entire raw specification before trusting a target in it.
: TARGET-IN ( str n -- n n bool )
   {: s:str entry:n :}
   0 READY ! 0 VALID !
   s SCAN-IN VALID !
   VALID @ 0= if 0 0 false exit then
   entry AT ;

: TARGET-ENTRY ( n -- n n bool )
   VALID @ 0= if drop 0 0 false exit then
   AT ;

\ Reverse lookup in raw or supplied source, after validating the whole table.
\ Overload names map to the first entry, the same marker a checker use carries.
: MARKER-IN ( str n -- n n n bool )
   {: s:str byte:n :}
   0 READY ! 0 VALID !
   s SCAN-IN 0= if 0 0 0 false exit then
   PRIM-SPEC:COUNT 0 ?do
      i AT {: start:n end:n found:bool :}
      found byte start >= and byte end <= and if
         i CANON-ENTRY {: canonical:n :}
         canonical AT {: at:n to:n located:bool :}
         -2 canonical - at to located unloop exit
      then
   loop
   0 0 0 false ;

\ The engine path and its matched entry offsets are read once per verifier
\ child. A missing or changed source has no location for any primitive.
: TARGET ( n -- str n n bool )
   {: entry:n :}
   READY @ 0= if
      1 READY !
      ENGINE-PATH if
         PATH$ READ-FILE if
            0 SOURCE-B SOURCE-U @ >str SCAN-IN VALID !
         then
      then
   then
   VALID @ 0= if PATH$ 0 0 false exit then
   PATH$ entry AT ;

;package
