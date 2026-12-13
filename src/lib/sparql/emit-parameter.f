\ The statement's writer, its parameters and its literals.
\
\ The text PostgreSQL reads decides the parameters: while compiling, a
\ parameter's number is provisional; the compile keeps those the written
\ statement reads, numbered in ascending provisional order, so each keeps
\ or lowers its number and a rewrite is never longer. A reference is
\ written as the byte $FF, which UTF-8 never holds, and its number: every
\ other byte is ASCII the compiler writes or a host text read as UTF-8.
\ One walk of the statement's rel marks the parameters it reads, which are
\ sent before the statement is written; each reference is then rewritten in
\ place.
\
\ The description's texts, a slot's `term`, a source's `graph` and a key
\ set's keys, are string literals: the host wrote them, store.f checked
\ them, and as parameters they would grow with the description past the
\ 65,535 one PostgreSQL call takes. A `rows` call's strings are
\ parameters, so a call read many times writes them once; PostgreSQL
\ inlines the function and plans on their values. The store does not say
\ their types, so they are untyped. So are the keys of a set the store
\ sends, one parameter per set and array text, cast to the set's type:
\ statements differing only in those keys are one text.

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

\ The datatype node's record, made with its IRI at the plan's first use of
\ the node.
: DATATYPE@ ( ^plan n -- ^datatype-member )
   {: plan dtype:n :}
   plan PLAN-DATATYPE-MEMBERS @ {: all:^ :}
   all VEC:COUNT 0 ?do
      all i VEC:AT {: m:^ :}
      m DATATYPE-MEMBER-NODE @ dtype = if m unloop exit then
   loop
   all VEC:PUSH {: m:^ :}
   dtype m DATATYPE-MEMBER-NODE !
   plan TREE dtype WHOLE-IRI$ m DATATYPE-MEMBER-IRI !
   s" " m DATATYPE-MEMBER-TEXT ! m ;

\ Writes the datatype node's member: the writer escapes it at the plan's
\ first literal of the datatype, and later ones copy the bytes kept.
: +DATATYPE ( ^JSON:writer ^plan n -- ^JSON:writer )
   {: writer plan dtype:n :}
   plan dtype DATATYPE@ {: m:^ :}
   m DATATYPE-MEMBER-TEXT @ {: kept:str :}
   kept STR:LEN 0<> if writer kept JSON:WRITE-RAW exit then
   m DATATYPE-MEMBER-IRI @ {: iri:str :}
   iri XSD-STRING$ STR:= if writer exit then
   writer JSON:WRITTEN$ STR:LEN {: from:n :}
   writer s" datatype" iri +TERM-MEMBER drop
   plan TREE writer JSON:WRITTEN$ from STR-SKIP COPY$
   m DATATYPE-MEMBER-TEXT !  writer ;

\ A headed IRI's term, its value written as the head's bytes then the text.
: HEADED-TERM ( ^JSON:writer ^syntax n -- ^JSON:writer )
   {: writer state term:n :}
   writer true TERM-START JSON:WRITE-STRING-START
   state term HEAD$ JSON:WRITE-STRING-PART
   state term TEXT$ JSON:WRITE-STRING-PART
   JSON:WRITE-STRING-END JSON:WRITE-OBJECT-END ;

: WRITE-TERM ( ^JSON:writer ^plan n -- ^JSON:writer )
   {: writer plan term:n :}
   plan TREE {: state :}
   state term NODE-C@ 0<> if writer state term HEADED-TERM exit then
   writer state term NODE-K N-IRI = TERM-START
   state term TEXT$ JSON:WRITE-STRING
   state term NODE-B@ dup 0<> if
      {: language:n :}
      \ A tag is ASCII letters, digits and -, none of which JSON escapes.
      s\" ,\"xml:lang\":\"" JSON:WRITE-RAW
      state language TEXT$ JSON:WRITE-RAW s\" \"" JSON:WRITE-RAW
   else drop state term NODE-A@ dup 0<> if
      {: dtype:n :} plan dtype +DATATYPE
   else drop then then JSON:WRITE-OBJECT-END ;

\ The literal node's datatype IRI, kept for the plan.
: NODE-DATATYPE$ ( ^plan n -- str )
   {: plan term:n :}
   plan TREE {: state :}
   state term NODE-B@ 0<> if
      s" http://www.w3.org/1999/02/22-rdf-syntax-ns#langString" exit
   then
   state term NODE-A@ {: datatype:n :}
   datatype 0= if XSD-STRING$ exit then
   plan datatype DATATYPE@ DATATYPE-MEMBER-IRI @ ;

\ Whether the literal node is a plain string.
: PLAIN? ( ^syntax n -- bool )
   {: state term:n :}
   state term NODE-B@ 0= state term NODE-A@ 0= and ;

\ The IRI or literal node's JSON text, valid until the plan's writer is
\ next used.
: TERM-JSON ( ^plan n -- str )
   {: plan node:n :}
   plan WRITER plan node WRITE-TERM JSON:WRITTEN$ ;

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
   uri if s" " else plan node NODE-DATATYPE$ then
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

\ Parameter k's term node, else its string's: 0, CALL-NODE or a KEYS-NODE.
: PARAMETER-NODE ( ^plan n -- n )
   {: plan k:n :}
   plan k PARAMETER@ @ {: v:n :}
   v 0< 0= if v exit then
   plan PLAN-TEXTED @ v invert [type] argument SEG-AT ARGUMENT-NODE @ ;

\ Appends the node, below 1 for a string, and the text to texted; the value
\ of their parameter.
: +TEXTED ( ^plan n str -- n )
   {: plan node:n text:str :}
   plan PLAN-TEXTED @ {: all:^ :}
   all [type] argument SEG-PUSH {: a:^ :}
   node a ARGUMENT-NODE ! text a ARGUMENT-TEXT !
   all SEG-COUNT 1- invert ;

\ A new parameter of the value; its number. Each holds 24 bytes or more of
\ the query's arena, which MOST-MAPPED bounds: its entry here and its own
\ node or texted argument. So a statement has at most 43,690, under
\ PostgreSQL's 65,535.
: NEW-PARAMETER ( ^plan n -- u16 )
   {: plan v:n :}
   plan PLAN-ARGUMENTS @ {: args:^ :}
   v args [type] n SEG-PUSH ! args SEG-COUNT >U16 ;

: STRING-HASH ( ^plan str -- n )
   {: plan text:str :}
   plan PLAN-STRINGS INTERNS-HASH {: sip :}
   sip text ABSORB-TEXT sip SIPHASH:FINISH ;

\ Runs trial q on its own parameters and strings in the work arena, which the
\ caller cuts after; its strings table sits over the plan's, so a string the
\ plan has keeps its number. q answers a rel, the parameter and texted counts
\ its kept part ends at and whether to keep it: on keep the plan takes that
\ part with the numbers q gave it, its strings interned in the plan's own
\ interns. The rest, and shared older slots TERM-TEXT writes in it, are put
\ back.
: IN-TRIAL ( ^plan [ -- ^rel n n bool ] -- ^rel bool )
   {: plan q :}
   plan PLAN-ARGUMENTS @ {: args:^ :}  plan PLAN-TEXTED @ {: texted:^ :}
   plan PLAN-NUMBERS @ {: numbers:^ :}  plan PLAN-STRINGS {: strings:^ :}
   strings INTERNS-NEWEST @ {: table :}  strings INTERNS-ARENA @ {: arena:^ :}
   args SEG-COUNT {: n0:n :}  texted SEG-COUNT {: t0:n :}
   args plan WORK-AL [type] n SEG-FORK {: fargs:^ :}
   fargs plan PLAN-ARGUMENTS !
   texted plan WORK-AL [type] argument SEG-FORK {: forked:^ :}
   forked plan PLAN-TEXTED !
   NULLABLE:NONE strings INTERNS-NEWEST !  plan WORK-ARENA strings INTERNS-ARENA !
   table strings ADD-TABLE INTERN-TABLE-OLDER !
   q execute {: r:^ na:n ta:n keep:bool :}
   keep if na else n0 then {: n1:n :}  keep if ta else t0 then {: t1:n :}
   fargs SEG-COUNT 1+ n1 1+ ?do
      plan i PARAMETER-NODE {: node:n :}
      node 0 > if 0 >U16 numbers node VEC:AT ! then
   loop
   n1 n0 ?do fargs i [type] n SEG-AT @ args [type] n SEG-PUSH ! loop
   t1 t0 ?do
      forked i [type] argument SEG-AT {: from:^ :}
      texted [type] argument SEG-PUSH {: to:^ :}
      from ARGUMENT-NODE @ {: node:n :}
      node to ARGUMENT-NODE !  from ARGUMENT-TEXT @ to ARGUMENT-TEXT !
      node 0 > if
         numbers node VEC:AT @ {: k:n :}
         k 0<> k n0 <= and if
            fargs k 1- [type] n SEG-AT @ args k 1- [type] n SEG-AT !
         then
      then
   loop
   forked SEG-COUNT t1 ?do
      forked i [type] argument SEG-AT ARGUMENT-NODE @ {: node:n :}
      node 0 > if
         numbers node VEC:AT @ {: k:n :}
         k 0<> if node args k 1- [type] n SEG-AT ! then
      then
   loop
   args plan PLAN-ARGUMENTS !  texted plan PLAN-TEXTED !
   table strings INTERNS-NEWEST !  arena strings INTERNS-ARENA !
   n1 n0 ?do
      args i [type] n SEG-AT @ {: v:n :}
      v 0< if
         texted v invert [type] argument SEG-AT {: a:^ :}
         a ARGUMENT-NODE @ 0 > 0= if
            strings plan a ARGUMENT-TEXT @ STRING-HASH i 1+ +INTERN
         then
      then
   loop r keep ;

$FF constant PARAMETER-BYTE

\ The cell with $80 in each byte that is PARAMETER-BYTE and 0 in every other:
\ the exact zero-byte test, on the cell inverted.
: PARAMETER-BYTES ( n -- n )
   invert dup $7F7F7F7F7F7F7F7F and $7F7F7F7F7F7F7F7F + or
   $7F7F7F7F7F7F7F7F or invert ;

\ The offset, from the offset on, of the text's next PARAMETER-BYTE; else
\ its length.
: NEXT-PARAMETER ( str n -- n )
   {: t:str at:n :}
   t STR:DATA {: d:^ :}  t STR:LEN {: len:n :}
   at begin dup 8 + len > if false else
      dup d + CELL-VIEW @ PARAMETER-BYTES 0=
   then while 8 + repeat
   begin dup len < if dup d + c@ PARAMETER-BYTE <> else false then
   while 1+ repeat ;

\ Writes `$` over each PARAMETER-BYTE of the text; $DB is PARAMETER-BYTE xor
\ `$`.
: DOLLARS ( str -- )
   {: t:str :}
   t STR:DATA {: d:^ :}  t STR:LEN {: len:n :}
   0 begin dup 8 + len > 0= while
      dup d + {: at:^ :}  at CELL-VIEW @ {: x:n :}
      x PARAMETER-BYTES {: m:n :}
      m 0<> if x m 7 rshift $DB * xor at CELL-VIEW ! then
      8 +
   repeat
   begin dup len < while
      dup d + {: at:^ :}
      at c@ PARAMETER-BYTE = if [char] $ at c! then 1+
   repeat drop ;

\ Marks in map each reference k the text holds at place k-1, k at most its
\ count.
: MARK-PARAMETERS ( str ^VEC:vector<u16> -- )
   {: text:str map:^ :}
   0 begin text swap NEXT-PARAMETER dup text STR:LEN < while
      {: at:n :}  text at REFERENCE {: k:n e:n :}
      1 map k 1- VEC:AT !  e
   repeat drop ;

\ Marks in map each reference the rel's text holds, its children's too;
\ answers the text's length.
: MARK-REL ( ^rel ^VEC:vector<u16> -- n )
   {: r:^ map:^ :}
   0 r REL-FIRST@ begin
      MATCH nullable
         none OF NULLABLE:NONE false ENDOF
         some OF {: p:^ :} p PIECE-TEXT @ {: t:str :}
            t map MARK-PARAMETERS t STR:LEN +
            p PIECE-REL @ MATCH nullable
               none OF ENDOF
               some OF map RECURSE + ENDOF
            ;MATCH
            r p NEXT-PIECE true
         ENDOF
      ;MATCH
   while repeat drop
   r OPEN$ {: open:str :} open map MARK-PARAMETERS open STR:LEN + ;

\ Numbers map's marked parameters from 1 in order; answers how many.
: NUMBER-MARKED ( ^VEC:vector<u16> -- n )
   {: map:^ :}
   0 map VEC:COUNT 0 ?do
      map i VEC:AT {: at:^ :}
      at @ 0<> if 1+ dup >U16 at ! then
   loop ;

\ Copies the text's n bytes from the first offset to the second, no later;
\ answers the second past them.
: SHIFT ( str n n n -- n )
   {: t:str from:n to:n len:n :}
   from to <> if t STR:DATA from + t STR:DATA to + len BYTE-COPY then
   to len + ;

\ Writes `$` and the number at the text's offset; answers the offset past.
: +REFERENCE ( str n n -- n )
   {: t:str at:n k:n :}
   k FMT:INT$ {: digits:str :}
   [char] $ t STR:DATA at + c!
   digits STR:DATA t STR:DATA at 1+ + digits STR:LEN BYTE-COPY
   at 1+ digits STR:LEN + ;

\ Numbers map's marks, then rewrites each reference k in place to `$` and map's
\ place k-1, which is k where all are read; answers the text's new length.
: RENUMBER ( str ^VEC:vector<u16> -- n )
   {: t:str map:^ :}
   map NUMBER-MARKED map VEC:COUNT = if
      t DOLLARS t STR:LEN exit
   then
   0 0 begin over t STR:LEN < while
      {: r:n w:n :}
      t r NEXT-PARAMETER {: p:n :}
      t r w p r - SHIFT {: at:n :}
      p t STR:LEN < if
         t p REFERENCE {: k:n e:n :}
         e t at map k 1- VEC:AT @ +REFERENCE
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

\ The IRI or literal node's JSON text, copied into its parameter's argument
\ where that has none: it lives as long as the plan.
: TERM-TEXT ( ^plan n -- str )
   {: plan node:n :}
   plan node TERM-PARAMETER {: k:n :}
   plan k PARAMETER-TEXT {: had:str :}
   had STR:LEN 0<> if had exit then
   plan TREE plan node TERM-JSON COPY$ {: text:str :}
   plan node text +TEXTED plan k PARAMETER@ ! text ;

\ The parameter number of the string under the node, 0 or a KEYS-NODE,
\ added on its first use. The text must live as long as the plan.
: TEXT-PARAMETER ( ^plan n str -- n )
   {: plan node:n text:str :}
   plan PLAN-STRINGS {: table:^ :}
   plan text STRING-HASH {: hash:n :}
   table hash
   [: plan over PARAMETER-NODE node = swap plan swap PARAMETER-TEXT text STR:=
      and ;]
      INTERNED {: found:n :}
   found 0<> if found exit then
   plan plan node text +TEXTED NEW-PARAMETER {: k:n :}
   table hash k +INTERN k ;

: STRING-PARAMETER ( ^plan str -- n ) 0 swap TEXT-PARAMETER ;

\ PostgreSQL's pg_type OID of text.
25 >U32 constant TEXT-OID

\ PostgreSQL's pg_type OID of jsonb.
3802 >U32 constant JSONB-OID

\ Appends reference k, PARAMETER-BYTE and k, in one append: a reference
\ never spans two strings of the rel.
: +PARAMETER ( ^rel n -- )
   {: v:^ k:n :}
   k FMT:INT$ {: digits:str :}
   v digits STR:LEN 1+ OPEN-BYTES {: at:^ :}
   PARAMETER-BYTE at c!
   digits STR:DATA at 1+ digits STR:LEN BYTE-COPY ;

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

\ Appends the call to the empty rel, each string a new parameter; its copies,
\ below 0 where a parameter outgrows its literal, make its length and copies
\ the call's bytes. A plan made for the parameters' values, as PostgreSQL
\ makes for an unnamed statement, sees them; a held statement's generic plan
\ does not, and reads F without them.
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

;package
