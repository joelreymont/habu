\ lsp-line.f - the language server's line readers: the LF-ended lines of a
\ text, and the top-level members of a line's JSON object, as each of the
\ checker's packets holds one.
\
\ STORAGE CLASS. CALLER-OWNED: a text read is the caller's; no module state.

require src/lib/string.f
require src/lib/string-option.f
require src/lib/adt/option.f
require src/lib/json.f
require src/lib/json/value.f

package LSP-LINE

private

10 constant LF

\ The line of the text at offset O, without its LF, and the offset after it.
: LINE ( str n -- str n )
   {: s:str o:n :}
   s STR:DATA o + s STR:LEN o - >str LF STR:INDEX-OF MATCH option
      none OF s STR:DATA o + s STR:LEN o - >str s STR:LEN ENDOF
      some OF IDX>N dup >r s STR:DATA o + swap >str o r> + 1+ ENDOF
   ;MATCH ;

public

: EACH-LINE ( str [ str -- ] -- )
   {: s:str q :}
   0 begin dup s STR:LEN < while
      s swap LINE >r q execute r>
   repeat drop ;

: HAS-LINE? ( str str -- bool )
   {: s:str k:str :}
   0 begin dup s STR:LEN < while
      s swap LINE >r k STR:= if r> drop true exit then r>
   repeat drop false ;

\ A string value's text between its quotes, escapes and all.
: RAW$ ( JSON:value -- str )
   JSON:TEXT$ {: t:str :}
   t STR:DATA 1+ t STR:LEN 2 - >str ;

private

: STRING-RAW ( JSON:value -- str bool )
   {: v :}
   v JSON:STRING? if v RAW$ true exit then
   s" " false ;

: CELL-INT ( JSON:value -- n bool )
   {: v :}
   v JSON:INTEGER? if v JSON:>N true exit then
   0 false ;

public

\ The raw text of the object's member K when it is a string.
: STRING-MEMBER ( JSON:value str -- str bool )
   JSON:FIND MATCH option
      none OF s" " false ENDOF
      some OF STRING-RAW ENDOF
   ;MATCH ;

\ The object's member K when it is an integer a cell holds; any other is as
\ good as absent.
: INT-MEMBER ( JSON:value str -- n bool )
   JSON:FIND MATCH option
      none OF 0 false ENDOF
      some OF CELL-INT ENDOF
   ;MATCH ;

;package
