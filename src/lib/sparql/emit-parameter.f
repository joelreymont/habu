\ The statement's writer, its parameters and its literals.
\
\ The text PostgreSQL reads decides the parameters: while compiling, a
\ parameter's number is provisional; EMIT keeps those the written statement
\ reads, numbered in ascending provisional order, so each keeps or lowers
\ its number and a rewrite is never longer. The scan reads the text forward
\ from its start in the states of PostgreSQL's lexer, scan.l, with
\ standard_conforming_strings on, its default: an identifier, a letter, `_`
\ or a byte past 127 then those, digits and `$`; '…' with '' doubled, and
\ E'…', a backslash escaping the next byte, where the `E` starts a token
\ (B'…', X'…', N'…' and U&'…' read as '…'), each continued by a `'` after
\ whitespace holding a line break; "…" with "" doubled, and U&"…" as it;
\ $tag$…$tag$; `--` to the line's end; nested `/* */`. None holds a
\ reference; elsewhere `$` and digits is one unless its value is 0. One
\ pass marks the read parameters; where one is unread, a second rewrites
\ each reference in place.
\
\ The description's texts, a slot's `term`, a source's `graph` and a key
\ set's keys, are string literals: the host wrote them, store.f checked
\ them, and as parameters they would grow with the description past the
\ 65,535 one PostgreSQL call takes. A `rows` call's strings are parameters
\ while the statement has room for them, so a call read many times writes
\ them once; PostgreSQL inlines the function and plans on their values. The
\ store does not say their types, so they are untyped.

require src/lib/sparql/store.f
require src/lib/json/write.f
require src/lib/fmt.f
require src/lib/sparql/syntax.f
require src/lib/sparql/segs.f
require src/lib/vector.f
require src/lib/sparql/iri.f
require src/lib/sparql/statement.f
require src/lib/sparql/write.f
require src/lib/sparql/lex.f
require src/lib/siphash.f
require src/lib/sparql/emit-plan.f

package SPARQL
private

: WRITER ( ^plan -- ^JSON:writer )
   PLAN-WRITER @ JSON:RESET ;

\ The writer's text, copied at its length: the next write reuses the writer.
: WRITER$ ( ^plan ^JSON:writer -- str )
   {: plan w :}
   plan TREE w JSON:WRITTEN$ COPY$ ;

: TYPE$ ( ^syntax n -- str )
   NODE-K N-IRI = if s" uri" else s" literal" then ;

\ A headed IRI's term, its value written as the head's bytes then the text.
: HEADED-TERM ( ^JSON:writer ^syntax n -- ^JSON:writer )
   {: writer state term:n :}
   writer JSON:WRITE-OBJECT-START
   s" type" s" uri" JSON:WRITE-FIELD-S JSON:WRITE-COMMA
   s" value" JSON:WRITE-KEY JSON:WRITE-STRING-START
   state term HEAD$ JSON:WRITE-STRING-PART
   state term TEXT$ JSON:WRITE-STRING-PART
   JSON:WRITE-STRING-END JSON:WRITE-OBJECT-END ;

: WRITE-TERM ( ^JSON:writer ^syntax n -- ^JSON:writer )
   {: writer state term:n :}
   state term NODE-C@ 0<> if writer state term HEADED-TERM exit then
   writer state term TYPE$ state term TEXT$ TERM-START
   state term NODE-B@ dup 0<> if
      {: language:n :}
      s" xml:lang" state language TEXT$ +TERM-MEMBER
   else drop state term NODE-A@ dup 0<> if
      state swap WHOLE-IRI$ {: dtype:str :}
      dtype XSD-STRING$ STR:= 0= if
         s" datatype" dtype +TERM-MEMBER
      then
   else drop then then JSON:WRITE-OBJECT-END ;

\ The literal node's datatype IRI.
: NODE-DATATYPE$ ( ^syntax n -- str )
   {: state term:n :}
   state term NODE-B@ 0<> if
      s" http://www.w3.org/1999/02/22-rdf-syntax-ns#langString" exit
   then
   state term NODE-A@ {: datatype:n :}
   datatype 0= if XSD-STRING$ exit then
   state datatype WHOLE-IRI$ ;

\ The IRI or literal node's JSON text, valid until the plan's writer is
\ next used.
: TERM-JSON ( ^plan n -- str )
   {: plan node:n :}
   plan WRITER plan TREE node WRITE-TERM JSON:WRITTEN$ ;

\ The IRI node's whole text, made in the buffer where it is headed.
: IRI-NAME ( ^syntax n ^VEC:vector<u8> -- str )
   {: state node:n buf:^ :}
   state node NODE-C@ 0= if state node TEXT$ exit then
   buf 0 VEC:RESIZE
   state node HEAD$ buf VEC:APPEND state node TEXT$ buf VEC:APPEND
   buf VEC:BYTES ;

\ The IRI or literal node's term, valid until the next call.
: NODE-KNOWN ( ^plan n -- ^known-term )
   {: plan node:n :}
   plan TREE {: state :}
   plan PLAN-CONSTANT {: term:^ :}
   state node NODE-K N-IRI = {: uri:bool :}
   uri term KNOWN-TERM-URI !
   uri if s" " else state node NODE-DATATYPE$ then
   term KNOWN-TERM-DATATYPE ! node term KNOWN-TERM-NODE ! term ;

\ Rejects the query at the node whose compile runs: what it may have at
\ most, and the fix.
: TOO-MANY ( ^plan str str -- )
   {: plan most:str fix:str :}
   plan TREE plan PLAN-NODE @ most fix REJECT-NODE ;

: PARAMETER@ ( ^plan n -- ^n )
   {: plan k:n :} plan PLAN-ARGUMENTS @ k 1- [type] n SEG-AT ;

\ Parameter k's text, empty for a term TERM-TEXT has not copied.
: PARAMETER-TEXT ( ^plan n -- str )
   {: plan k:n :}
   plan k PARAMETER@ @ {: v:n :}
   v 0< 0= if s" " exit then
   plan PLAN-TEXTED @ v invert [type] argument SEG-AT ARGUMENT-TEXT @ ;

\ Parameter k's term node, 0 for a string, CALL-NODE for a call's.
: PARAMETER-NODE ( ^plan n -- n )
   {: plan k:n :}
   plan k PARAMETER@ @ {: v:n :}
   v 0< 0= if v exit then
   plan PLAN-TEXTED @ v invert [type] argument SEG-AT ARGUMENT-NODE @ ;

\ Appends the node, 0 or CALL-NODE for a string, and the text to texted; the
\ value of their parameter.
: +TEXTED ( ^plan n str -- n )
   {: plan node:n text:str :}
   plan PLAN-TEXTED @ {: all:^ :}
   all [type] argument SEG-PUSH {: a:^ :}
   node a ARGUMENT-NODE ! text a ARGUMENT-TEXT !
   all SEG-COUNT 1- invert ;

\ A new parameter of the value; its number. But for calls' strings, a query
\ makes under 16,400: each is a term or text it writes, or one of a dozen.
: NEW-PARAMETER ( ^plan n -- u16 )
   {: plan v:n :}
   plan PLAN-ARGUMENTS @ {: args:^ :}
   v args [type] n SEG-PUSH ! args SEG-COUNT >U16 ;

\ The text's byte at the offset, -1 past its end.
: BYTE-AT ( str n -- n )
   {: t:str at:n :}
   at t STR:LEN < if t STR:DATA at + c@ else -1 then ;

\ Whether the byte, -1 for none, may start an unquoted identifier.
: IDENT-START? ( n -- bool )
   {: b:n :} b 0< if false else b SQL-CLASS SQL-LETTER >= then ;

\ Past the text quoted by q from the offset on, a doubled q inside it, and
\ where escapes is true a backslash's next byte too.
: PAST-QUOTED ( str n n bool -- n )
   {: t:str at:n q:n escapes:bool :}
   t STR:DATA {: d:^ :}  t STR:LEN {: len:n :}
   at begin dup len < while
      {: p:n :} d p + c@ {: b:n :}
      b q = if
         t p 1+ BYTE-AT q = if p 2 + else p 1+ exit then
      else b [char] \ = escapes and if p 2 + else p 1+ then then
   repeat ;

\ Past the `--` comment at the offset, to its line's end.
: PAST-LINE ( str n -- n )
   {: t:str at:n :}
   at begin dup t STR:LEN < while
      {: p:n :} t p BYTE-AT {: b:n :}
      b 10 = b 13 = or if p exit then p 1+
   repeat ;

\ Past the quote continuation from the offset, just past a closing `'`:
\ spaces and `--` comments holding a line break, no \v before it, then the
\ `'` that reopens the text; -1 where none is there.
: REOPENED ( str n -- n )
   {: t:str at:n :}
   at false begin
      {: p:n nl:bool :} t p BYTE-AT {: b:n :}
      b 10 = b 13 = or if p 1+ true
      else b 32 = b 9 = or b 12 = or b 11 = nl and or if p 1+ nl
      else b [char] - = t p 1+ BYTE-AT [char] - = and if t p PAST-LINE nl
      else b [char] ' = nl and if p 1+ else -1 then exit
      then then then
   again ;

\ Past the '' text whose body starts at the offset, and the texts its quote
\ continuations join to it; escapes as PAST-QUOTED takes it.
: PAST-TEXT ( str n bool -- n )
   {: t:str at:n escapes:bool :}
   at begin
      t swap [char] ' escapes PAST-QUOTED {: e:n :}
      t e REOPENED dup 0< if drop e exit then
   again ;

\ Past the identifier characters from the offset on, `$` not among them.
: PAST-TAG ( str n -- n )
   {: t:str at:n :}
   at begin dup t STR:LEN < while
      {: p:n :} t p BYTE-AT {: b:n :}
      b SQL-CLASS SQL-DIGIT < if p exit then p 1+
   repeat ;

\ The length of the dollar quote delimiter at the offset, `$` its tag `$`,
\ the tag empty or an identifier with no `$`; 0 where none is there.
: DOLLAR-TAG ( str n -- n )
   {: t:str at:n :}
   t at 1+ BYTE-AT IDENT-START? if t at 1+ PAST-TAG else at 1+ then
   {: e:n :}
   t e BYTE-AT [char] $ = if e 1+ at - else 0 then ;

\ Past the dollar quote whose delimiter, k bytes, is at the offset.
: PAST-DOLLARS ( str n n -- n )
   {: t:str at:n k:n :}
   t at k STR:SLICE {: tag:str :}
   at k + begin dup t STR:LEN < while
      {: p:n :} t p tag HOLDS-HERE? if p k + exit then p 1+
   repeat ;

\ Past the `/*` comment at the offset and the ones nested in it.
: PAST-COMMENT ( str n -- n )
   {: t:str at:n :}
   at 2 + 1 begin dup 0 > while
      {: p:n depth:n :}
      p t STR:LEN < 0= if p exit then
      t p s" /*" HOLDS-HERE? if p 2 + depth 1+ else
      t p s" */" HOLDS-HERE? if p 2 + depth 1- else
      p 1+ depth then then
   repeat drop ;

\ Past the digits from the offset on.
: PAST-DIGITS ( str n -- n )
   {: t:str at:n :}
   at begin dup t STR:LEN < while
      {: p:n :} t p BYTE-AT DIGIT? 0= if p exit then p 1+
   repeat ;

\ The number of the `$` and digits at the offset, and the offset past them.
: REFERENCE ( str n -- n n )
   {: t:str at:n :}
   t at 1+ PAST-DIGITS {: e:n :}
   0 e at 1+ ?do 10 * t i BYTE-AT [char] 0 - + loop e ;

\ The offset past the plain-state token at the offset: an identifier, a text,
\ a quoted identifier, `$` and digits, a dollar quote, a comment or a byte.
: PAST-SQL-TOKEN ( str n -- n )
   {: t:str p:n :}
   t p BYTE-AT SQL-CLASS {: c:n :}
   c SQL-LETTER >= if
      c SQL-E = if t p 1+ BYTE-AT [char] ' = else false then
      if t p 2 + true PAST-TEXT else t p TOKEN-LEN p + then
   else c SQL-QUOTE = if t p 1+ false PAST-TEXT
   else c SQL-DQUOTE = if t p 1+ [char] " false PAST-QUOTED
   else c SQL-DOLLAR = if
      t p 1+ BYTE-AT DIGIT? if t p REFERENCE nip
      else
         t p DOLLAR-TAG {: k:n :}
         k 0= if p 1+ else t p k PAST-DOLLARS then
      then
   else c SQL-DASH = t p 1+ BYTE-AT [char] - = and if t p PAST-LINE
   else c SQL-SLASH = t p 1+ BYTE-AT [char] * = and if t p PAST-COMMENT
   else p 1+
   then then then then then then ;

\ The offset of the first parameter reference from the offset, where a token
\ starts in plain state, on; else the text's length.
: NEXT-REFERENCE ( str n -- n )
   {: t:str at:n :}
   t STR:DATA {: d:^ :}  t STR:LEN {: len:n :}
   SQL-CLASSES BYTE-VIEW {: cls:^ :}
   at begin dup len < while
      {: p:n :} d p + c@ cls + c@ {: c:n :}
      c SQL-NONE = if p 1+
      else c SQL-DOLLAR = t p 1+ BYTE-AT DIGIT? and if
         t p REFERENCE {: k:n e:n :} k 0<> if p exit then e
      else t p PAST-SQL-TOKEN
      then then
   repeat len min ;

\ The offset of the first unquoted identifier from the offset, where a
\ token starts in plain state, on; else the text's length.
: NEXT-IDENTIFIER ( str n -- n )
   {: t:str at:n :}
   t STR:DATA {: d:^ :}  t STR:LEN {: len:n :}
   SQL-CLASSES BYTE-VIEW {: cls:^ :}
   at begin dup len < while
      {: p:n :} d p + c@ cls + c@ {: c:n :}
      c SQL-NONE = if p 1+
      else c SQL-LETTER >= if
         c SQL-E = t p 1+ BYTE-AT [char] ' = and 0= if p exit then
         t p PAST-SQL-TOKEN
      else t p PAST-SQL-TOKEN
      then then
   repeat len min ;

\ Marks in map each parameter the text reads, $k at place k-1, of those map
\ has places for.
: MARK-READ ( str ^VEC:vector<u16> -- )
   {: t:str map:^ :}
   t 0 NEXT-REFERENCE begin dup t STR:LEN < while
      {: p:n :} t p REFERENCE {: k:n e:n :}
      k map VEC:COUNT <= if 1 map k 1- VEC:AT ! then
      t e NEXT-REFERENCE
   repeat drop ;

\ Numbers map's marked parameters from 1 in order; answers how many.
: NUMBER-MARKED ( ^VEC:vector<u16> -- n )
   {: map:^ :}
   0 map VEC:COUNT 0 ?do
      map i VEC:AT {: at:^ :}
      at @ 0<> if 1+ dup >U16 at ! then
   loop ;

\ Reference k's number by map, or past map's places, k less them plus kept.
: RENUMBERED ( ^VEC:vector<u16> n n -- n )
   {: map:^ kept:n k:n :}
   k map VEC:COUNT <= if map k 1- VEC:AT @ exit then
   k map VEC:COUNT - kept + ;

\ Copies the text's n bytes from the first offset to the second, no later;
\ answers the second past them.
: SHIFT ( str n n n -- n )
   {: t:str from:n to:n len:n :}
   t STR:DATA from + t STR:DATA to + len BYTE-COPY to len + ;

\ Writes `$` and the number at the text's offset; answers the offset past.
: +REFERENCE ( str n n -- n )
   {: t:str at:n k:n :}
   k FMT:INT$ {: digits:str :}
   [char] $ t STR:DATA at + c!
   digits STR:DATA t STR:DATA at 1+ + digits STR:LEN BYTE-COPY
   at 1+ digits STR:LEN + ;

\ Rewrites in place each reference of the text to its RENUMBERED number,
\ closing the gaps; answers the text's new length.
: RENUMBER ( str ^VEC:vector<u16> n -- n )
   {: t:str map:^ kept:n :}
   0 0 begin over t STR:LEN < while
      {: r:n w:n :}
      t r NEXT-REFERENCE {: p:n :}
      t r w p r - SHIFT {: at:n :}
      p t STR:LEN < if
         t p REFERENCE {: k:n e:n :}
         e t at map kept k RENUMBERED +REFERENCE
      else p at then
   repeat nip ;

\ The term node's parameter number in this compile, given at its first use.
: TERM-PARAMETER ( ^plan n -- n )
   {: plan node:n :}
   plan PLAN-NUMBERS @ node VEC:AT {: at:^ :}
   at @ {: k:n :}
   k 0<> if k exit then
   plan node NEW-PARAMETER {: new:u16 :}
   new at ! new ;

\ The constant node's kept place, -1 until KEEP-TERM gives it one.
: KEPT-TERM ( ^plan n -- n )
   {: plan node:n :}
   plan PLAN-KEPT-PLACES @ node VEC:AT @ 1- ;

\ The constant node's kept place, given at its first use with its text
\ found once among the store's texts.
: KEEP-TERM ( ^plan n -- n )
   {: plan node:n :}
   plan node KEPT-TERM {: had:n :}
   had 0< 0= if had exit then
   plan PLAN-KEPT @ {: kept:^ :}
   plan PLAN-STORE @ STORE-TEXTS @ plan node TERM-JSON FIND-MEMBER
   >U32 kept VEC:PUSH !
   kept VEC:COUNT {: k:n :}
   k >U16 plan PLAN-KEPT-PLACES @ node VEC:AT ! k 1- ;

: TEXT-PLACE ( ^plan n -- n )
   {: plan k:n :}
   plan PLAN-KEPT @ k VEC:AT @ ;

\ Kept place k's text among the store's texts and true, or false where
\ the store states none: an absent store term fits no slot or graph.
: KEPT-TEXT ( ^plan n -- str bool )
   {: plan k:n :}
   plan PLAN-STORE @ STORE-TEXTS @ {: texts:^ :}
   plan k TEXT-PLACE {: m:n :}
   m texts VEC:COUNT = if s" " false exit then
   texts m VEC:AT MEMBER-NAME @ true ;

\ Whether the store's text t is kept place k's.
: KEPT-SAME? ( ^plan n str -- bool )
   {: plan k:n t:str :}
   plan k KEPT-TEXT {: s:str has:bool :}
   has if s t STR:= else false then ;

\ The IRI or literal node's JSON text, copied once into its parameter's
\ argument: it lives as long as the plan.
: TERM-TEXT ( ^plan n -- str )
   {: plan node:n :}
   plan node TERM-PARAMETER {: k:n :}
   plan k PARAMETER-TEXT {: had:str :}
   had STR:LEN 0<> if had exit then
   plan TREE plan node TERM-JSON COPY$ {: text:str :}
   plan node text +TEXTED plan k PARAMETER@ ! text ;

: STRING-HASH ( ^plan str -- n )
   {: plan text:str :}
   plan PLAN-STRINGS INTERNS-HASH {: sip :}
   sip text ABSORB-TEXT sip SIPHASH:FINISH ;

\ The string's parameter number, added on its first use. The text must
\ live as long as the plan.
: STRING-PARAMETER ( ^plan str -- n )
   {: plan text:str :}
   plan PLAN-STRINGS {: table:^ :}
   plan text STRING-HASH {: hash:n :}
   table hash [: plan swap PARAMETER-TEXT text STR:= ;]
      INTERNED {: found:n :}
   found 0<> if found exit then
   plan plan 0 text +TEXTED NEW-PARAMETER {: k:n :}
   table hash k +INTERN k ;

\ PostgreSQL's pg_type OID of text.
25 >U32 constant TEXT-OID

\ PostgreSQL's pg_type OID of jsonb.
3802 >U32 constant JSONB-OID

\ Appends parameter k, `$k`.
: +PARAMETER ( ^rel n -- )
   {: v:^ k:n :} v s" $" +SQL v k +INT ;

\ Appends the term node's parameter, JSONB.
: +TERM-ARG ( ^plan ^rel n -- )
   {: plan v:^ node:n :} v plan node TERM-PARAMETER +PARAMETER ;

\ A leaf of the term node's parameter, JSONB.
: TERM-ARG ( ^plan n -- ^rel )
   {: plan node:n :} plan NEW-SQL {: v:^ :} plan v node +TERM-ARG v ;

\ Appends the text inside an E'' literal, each `\` and `'` doubled: `\'`
\ is rejected under backslash_quote off and unsafe in a multibyte encoding.
: +ESCAPED ( ^rel str -- )
   {: v:^ t:str :}
   0 t STR:LEN 0 ?do
      t STR:DATA i + c@ {: b:n :}
      b [char] \ = b [char] ' = or if
         {: from:n :} v t from i 1+ from - STR:SLICE +SQL
         b v +BYTE c! i 1+
      then
   loop {: from:n :}
   v t from t STR:LEN from - STR:SLICE +SQL ;

\ Appends the description's JSON term as an E'' literal, untyped.
: +TERM-STRING ( ^rel str -- )
   {: v:^ t:str :} v s" E'" +SQL v t +ESCAPED v s" '" +SQL ;

\ Appends the description's JSON term as a literal, JSONB.
: +TERM-LITERAL ( ^rel str -- )
   {: v:^ t:str :} v t +TERM-STRING v s" ::jsonb" +SQL ;

\ A leaf of the description's JSON term as a literal.
: TERM-LITERAL ( ^plan str -- ^rel )
   {: plan t:str :} plan NEW-SQL {: v:^ :} v t +TERM-LITERAL v ;

\ Appends the string's parameter, text.
: +TEXT-ARG ( ^plan ^rel str -- )
   {: plan v:^ text:str :} v plan text STRING-PARAMETER +PARAMETER ;

: STRING+ ( ^plan str -- )
   {: plan a:str :} plan plan PLAN-OUT @ a +TEXT-ARG ;

\ Appends the number's parameter, text.
: +NUMBER-ARG ( ^plan ^rel n -- )
   {: plan v:^ value:n :}
   plan v plan TREE s" " value FMT:INT$ JOIN$ +TEXT-ARG ;

\ PostgreSQL's pg_type OID of unknown, a quoted literal's type, which a
\ parameter's use decides.
705 >U32 constant UNKNOWN-OID

\ The parameters a statement's calls may take: PostgreSQL's 65,535 less the
\ 16,400 NEW-PARAMETER leaves the query.
49135 constant CALLS-MOST

\ Appends the call to the empty rel, each string a new parameter; its copies,
\ below 0 where a parameter outgrows its literal, make its length and copies
\ the call's bytes.
: +ROWS-CALL ( ^plan ^rel ^rows-call -- )
   {: plan v:^ c:^ :}
   c ROWS-CALL-TEXT @ {: f:str :}  c ROWS-CALL-STRINGS @ {: ss:^ :}
   0 ss VEC:COUNT 0 ?do
      {: at:n :} ss i VEC:AT {: s:^ :}
      s CALL-STRING-FROM @ s CALL-STRING-END @ {: from:n end:n :}
      v f at from at - STR:SLICE +SQL
      v plan plan CALL-NODE f from 1+ end from - 2 - STR:SLICE +TEXTED
      NEW-PARAMETER +PARAMETER end
   loop {: at:n :}
   v f at f STR:LEN at - STR:SLICE +SQL
   f STR:LEN v SQL-LEN - v +COPIES ;

\ Appends the origin's `rows` F, a call by its one rel in the statement.
: +ROWS-F ( ^plan ^rel ^origin -- )
   {: plan v:^ o:^ :}
   o ORIGIN-CALL @ {: k:n :}
   k 0< if v o ORIGIN-ROWS @ +TEXT exit then
   plan PLAN-CALLS @ k VEC:AT {: r:^ :}
   r CALL-READ-REL @ NULL-PTR = if
      plan PLAN-STORE @ STORE-CALLS @ k VEC:AT {: c:^ :}
      plan PLAN-ARGUMENTS @ SEG-COUNT {: n:n :}
      n c ROWS-CALL-STRINGS @ VEC:COUNT + CALLS-MOST > if
         v o ORIGIN-ROWS @ +TEXT exit
      then
      plan PLAN-STATEMENT @ NEW-REL {: w:^ :}
      plan w c +ROWS-CALL  w r CALL-READ-REL !
   then v r CALL-READ-REL @ END-OPEN ;

\ Rewrites the vector's text from the offset by map and cuts it there.
: RENUMBER-IN ( ^VEC:vector<u8> n ^VEC:vector<u16> n -- )
   {: v:^ at:n map:^ kept:n :}
   v VEC:BYTES at STR-SKIP map kept RENUMBER {: len:n :}
   v at len + VEC:RESIZE ;

\ Keeps the parameters the statement from sql's offset reads and rewrites
\ it by a map; answers it, each parameter's new number, 0 for unread.
: READ-PARAMETERS ( ^plan ^VEC:vector<u8> n -- ^VEC:vector<u16> )
   {: plan sql:^ at:n :}
   plan AL plan PLAN-ARGUMENTS @ SEG-COUNT [type] u16 VEC:NEW {: map:^ :}
   sql VEC:BYTES at STR-SKIP map MARK-READ
   map NUMBER-MARKED {: kept:n :}
   kept map VEC:COUNT = if map exit then
   sql at map kept RENUMBER-IN
   map ;

;package
