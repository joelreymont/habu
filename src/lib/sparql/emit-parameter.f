\ The statement's writer, its parameters and its literals.
\
\ The description's texts, a slot's `term`, a source's `graph` and a key
\ set's keys, are string literals: the host wrote them, store.f checked
\ them, and as parameters they would grow with the description past the
\ 65,535 one PostgreSQL call takes.

require src/lib/sparql/store.f
require src/lib/json/write.f
require src/lib/fmt.f
require src/lib/sparql/syntax.f
require src/lib/sparql/segs.f
require src/lib/vector.f
require src/lib/sparql/iri.f
require src/lib/sparql/statement.f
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
      dtype s" http://www.w3.org/2001/XMLSchema#string" STR:= 0= if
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
   datatype 0= if s" http://www.w3.org/2001/XMLSchema#string" exit then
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

\ Rejects the whole query: what it may have at most, and the fix.
: TOO-MANY ( ^plan str str -- )
   {: plan most:str fix:str :}
   plan TREE dup SYNTAX-SOURCE @ str> nip most fix REJECT-TOKEN ;

: PARAMETER@ ( ^plan n -- ^n )
   {: plan k:n :} plan PLAN-ARGUMENTS @ k 1- SEG-AT ;

\ Parameter k's text, empty for a term TERM-TEXT has not copied.
: PARAMETER-TEXT ( ^plan n -- str )
   {: plan k:n :}
   plan k PARAMETER@ @ {: v:n :}
   v 0< 0= if s" " exit then
   plan PLAN-TEXTED @ v invert SEG-AT ARGUMENT-TEXT @ ;

\ Parameter k's term node, 0 for a string.
: PARAMETER-NODE ( ^plan n -- n )
   {: plan k:n :}
   plan k PARAMETER@ @ {: v:n :}
   v 0< 0= if v exit then
   plan PLAN-TEXTED @ v invert SEG-AT ARGUMENT-NODE @ ;

\ Appends the node, 0 for a string, and the text to texted; the value of
\ their parameter.
: +TEXTED ( ^plan n str -- n )
   {: plan node:n text:str :}
   plan PLAN-TEXTED @ {: all:^ :}
   all SEG-PUSH {: a:^ :}
   node a ARGUMENT-NODE ! text a ARGUMENT-TEXT !
   all SEG-COUNT 1- invert ;

\ A new parameter of the value; its number. A query makes under 16,400 of
\ PostgreSQL's 65,535: each is a term or text it writes, or one of a dozen.
: NEW-PARAMETER ( ^plan n -- n )
   {: plan v:n :}
   plan PLAN-ARGUMENTS @ {: args:^ :}
   v args SEG-PUSH ! args SEG-COUNT ;

\ The term node's parameter number in this compile, given at its first use.
: TERM-PARAMETER ( ^plan n -- n )
   {: plan node:n :}
   plan PLAN-NUMBERS @ node ENTRY {: at :}
   at LE:U16@ {: k:n :}
   k 0<> if k exit then
   plan node NEW-PARAMETER {: new:n :}
   new at LE:U16! new ;

\ The constant node's kept place, -1 until KEEP-TERM gives it one.
: KEPT-TERM ( ^plan n -- n )
   {: plan node:n :}
   plan PLAN-NUMBERS @ node ENTRY 2 + LE:U16@ 1- ;

\ The constant node's kept place, given at its first use with its text
\ found once among the store's texts.
: KEEP-TERM ( ^plan n -- n )
   {: plan node:n :}
   plan node KEPT-TERM {: had:n :}
   had 0< 0= if had exit then
   plan PLAN-KEPT @ {: kept:^ :}
   kept VEC:COUNT 4 / {: k:n :}
   kept k 1+ 4 * VEC:ENSURE
   plan PLAN-STORE @ STORE-TEXTS @ plan node TERM-JSON FIND-MEMBER
   kept k 4 * VEC:AT LE:U32!
   k 1+ plan PLAN-NUMBERS @ node ENTRY 2 + LE:U16! k ;

\ Kept place k's text among the store's texts and true, or false where
\ the store states none: an absent store term fits no slot or graph.
: KEPT-TEXT ( ^plan n -- str bool )
   {: plan k:n :}
   plan PLAN-STORE @ STORE-TEXTS @ {: texts:^ :}
   plan PLAN-KEPT @ k 4 * VEC:AT LE:U32@ {: m:n :}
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

: ABSORB-TEXT ( ^SIPHASH:state str -- )
   {: sip text:str :}
   sip text STR:LEN SIPHASH:ABSORB-WORD sip text SIPHASH:ABSORB$ ;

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
25 constant TEXT-OID

\ PostgreSQL's pg_type OID of jsonb.
3802 constant JSONB-OID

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

;package
