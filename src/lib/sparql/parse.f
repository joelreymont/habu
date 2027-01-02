\ SPARQL Query grammar. PARSE-IN owns no memory: the supplied arena retains
\ its syntax and decoded terms until the caller finishes the query.

require src/lib/sparql/pattern.f
require src/lib/sparql/validate.f
require src/lib/sparql/terms.f
require src/lib/sparql/expression.f
require src/lib/sparql/lex.f
require src/lib/sparql/iri.f
require src/lib/sparql/syntax.f
require src/lib/vector.f

package SPARQL
private

: FILL-PROJECTION-FOLLOWS ( -- )
   S-PROJECTION-FOLLOWS {: s:n :}
   s T-VAR +KIND-SET  s [char] ( +ID-SET  s K-FROM +ID-SET
   s K-WHERE +ID-SET  s [char] { +ID-SET ;
FILL-PROJECTION-FOLLOWS

\ Whether the current token may follow a projected item: another item,
\ FROM, WHERE or the pattern's {.
: PROJECTION-FOLLOWS? ( ^syntax -- bool )
   {: state :}
   state S-PROJECTION-FOLLOWS KIND-ANY?
   state S-PROJECTION-FOLLOWS IS-ANY? or ;

: PROJECTION ( ^syntax n -- )
   {: state query:n :}
   state K-DISTINCT TAKE? if
      state query F-DISTINCT NODE-FLAGS!
   else state K-REDUCED TAKE? drop then
   state [char] * IS? if
      state query state SYNTAX-CURSOR @ QUERY-STAR!
      state NEXT-TOKEN
      state query state query NODE-FLAGS@ F-STAR + NODE-FLAGS! exit
   then
   0 begin
      state TOKEN-K T-VAR = state [char] ( IS? or
   while
      state TOKEN-K T-VAR = if state READ-VAR
      else state [: PROJECTION-FOLLOWS? ;] ALIAS then
      state swap rot CONS
   repeat
   dup 0= if
      state s" *, a variable or (expression AS ?name)"
         s" write * or the variables to select" REJECT
   then
   state swap REVERSE state query rot NODE-A! ;

\ Whether the token text starts a solution modifier.
: MODIFIER? ( str -- bool )
   TEXT-ID ID-SETS @ S-MODIFIER and 0<> ;

\ Whether the token text may follow a modifier's list: a modifier, VALUES
\ or the end of the query, which is empty.
: LIST-END? ( str -- bool )
   {: t:str :}
   t STR:LEN 0=  t TEXT-ID ID-SETS @ S-LIST-END and 0<> or ;

: FILL-LIST-END ( -- )
   S-MODIFIER S-LIST-END or {: s:n :}
   S-LIST-END K-VALUES +ID-SET  s K-GROUP +ID-SET  s K-HAVING +ID-SET
   s K-ORDER +ID-SET  s K-LIMIT +ID-SET  s K-OFFSET +ID-SET ;
FILL-LIST-END

\ Whether the token may follow a modifier's list: LIST-END? of its text,
\ or }.
: MODIFIER-END? ( ^syntax -- bool )
   {: state :}
   state TOKEN$ STR:LEN 0= state S-LIST-END S-GROUP-END or IS-ANY? or ;

: GROUP-EXPRESSION ( ^syntax [ ^syntax -- bool ] -- n )
   {: state follows :}
   state SYNTAX-CURSOR @ {: start:n :}
   state [char] ( TAKE? if
      state 0 follows EXPRESSION {: expression:n :}
      state K-AS TAKE? if
         state T-VAR s" a variable" [: [char] ) IS? ;] REQUIRE-KIND
         state N-ALIAS expression state READ-VAR BINARY-NODE {: alias:n :}
         state alias start NODE-TOKEN!
         state s" " follows CLOSE-PAREN alias exit
      then
      state follows CLOSE-OPERATION
      state start WHOLE-CONDITION expression exit
   then
   state TOKEN-K T-VAR = if state VAR-CONDITION
   else state follows CONSTRAINT then ;

\ The fix of an empty GROUP BY: the plain variables query n selects, else
\ those its pattern binds, else its removal.
: GROUP-BY-FIX ( ^syntax n -- str )
   {: state query:n :}
   state NEW-SET {: keys :}
   state query NODE-A@ begin dup 0<> while
      {: list:n :}
      state keys  state list NODE-A@  SCOPE-ADD
      state list NODE-B@
   repeat drop
   keys MEMBER-COUNT 0= if state state query NODE-B@ SCOPE else keys then
      {: names :}
   names MEMBER-COUNT 0= if s" remove GROUP BY" exit then
   state s" write " state query names VARS-FIX JOIN$
   state swap s"  after GROUP BY" JOIN$ ;

\ GROUP BY's keys, read past GROUP, where their node is placed.
: GROUP-BY ( ^syntax n -- n )
   {: state query:n :}
   state PREVIOUS-AT {: at:n :}
   state K-BY EXPECT
   0 begin
      state EXPRESSION-START?
   while
      state [: dup EXPRESSION-START? swap MODIFIER-END? or ;]
      GROUP-EXPRESSION state swap rot CONS
   repeat
   dup 0= if
      state s" a variable or expression to group by"
         state query GROUP-BY-FIX REJECT
   then
   state swap REVERSE {: expressions:n :}
   state N-GROUPBY expressions UNARY-NODE {: by:n :}
   state by at NODE-TOKEN! by ;

\ HAVING's conditions, read past HAVING, where their node is placed.
: HAVING-EXPRESSIONS ( ^syntax -- n )
   {: state :}
   state PREVIOUS-AT {: at:n :}
   0 begin
      state EXPRESSION-START?
   while
      state [: dup EXPRESSION-START? swap MODIFIER-END? or ;]
      CONSTRAINT state swap rot CONS
   repeat
   dup 0= if
      state s" a condition in parentheses or a function call"
         s" write a condition in parentheses after HAVING" REJECT
   then
   state swap REVERSE {: expressions:n :}
   state N-HAVING expressions UNARY-NODE {: having:n :}
   state having at NODE-TOKEN! having ;

: ORDER-BY ( ^syntax -- n )
   {: state :}
   state K-BY TAKE? 0= if state state MODIFIER-END? NO-BY then
   0 begin
      state ORDER-START?
   while
      state [: dup ORDER-START? swap MODIFIER-END? or ;]
      ORDER-CONDITION state swap rot CONS
   repeat
   dup 0= if state state MODIFIER-END? NO-ORDER then
   state swap REVERSE ;

: READ-SLICE ( ^syntax n n -- n )
   {: state kind:n at:n :}
   state T-INTEGER s" a non-negative integer"
      [: MODIFIER-END? ;] REQUIRE-KIND
   state TOKEN$ STR:>NUMBER? MATCH option
      none OF -1 ENDOF
      some OF ENDOF
   ;MATCH {: value:n :}
   value 0 < if
      state s" an integer that fits 64 bits"
         s" write at most 9223372036854775807" REJECT
   then state NEXT-TOKEN
   state kind at PLACED-NODE {: node:n :}
   state node value NODE-VALUE! node ;

: CONCAT-LISTS ( ^syntax n n -- n )
   {: state left:n right:n :}
   left 0= if right exit then
   left begin state over NODE-B@ 0<> while
      state swap NODE-B@
   repeat
   state swap right NODE-B! left ;

: ADD-SLICE ( ^syntax n n -- n )
   {: state list:n kind:n :}
   state PREVIOUS-AT {: at:n :}
   state list state state kind at READ-SLICE 0 CONS CONCAT-LISTS ;

: MODIFIERS ( ^syntax n -- )
   {: state query:n :}
   state K-GROUP TAKE? if
      state state query GROUP-BY 0 CONS
   else 0 then
   state K-HAVING TAKE? if
      state HAVING-EXPRESSIONS state swap rot CONS
   then state swap REVERSE
   state K-ORDER TAKE? if
      state swap state ORDER-BY CONCAT-LISTS
   then
   state K-LIMIT TAKE? if
      state swap N-LIMIT ADD-SLICE
      state K-OFFSET TAKE? if
         state swap N-OFFSET ADD-SLICE
      then
   else state K-OFFSET TAKE? if
      state swap N-OFFSET ADD-SLICE
      state K-LIMIT TAKE? if
         state swap N-LIMIT ADD-SLICE
      then
   then then state query rot NODE-D! ;

\ Whether the token after the current one is the text.
: NEXT-IS? ( ^syntax str -- bool )
   {: state t:str :} state NEXT-TOKEN$ t STR:= ;

\ The fix of a missing WHERE: a word before { is a misspelt one, and a
\ triple before a } lacks the WHERE { that opens its group.
: WHERE-FIX ( ^syntax -- str )
   {: state :}
   state K-FROM IS? if
      s" remove FROM, any NAMED and its IRI: the base you query is the dataset"
      exit
   then
   state TOKEN-K T-WORD =  state s" {" NEXT-IS?  and if
      s" replace it with WHERE" exit
   then
   state GRAPH-NODE?  state s" }" CLOSER-AHEAD?  and if
      s" write WHERE { here" exit
   then s" write the pattern as WHERE { ... }" ;

: WHERE-GROUP ( ^syntax n -- )
   {: state query:n :}
   state K-WHERE TAKE? 0= state [char] { IS? 0= and if
      state s" WHERE or {" state WHERE-FIX REJECT
   then state GROUP-PATTERN state query rot NODE-B! ;

: TAIL-VALUES ( ^syntax n -- )
   {: state query:n :}
   state K-VALUES TAKE? 0= if exit then
   state [: dup END? swap [char] } IS? or ;] VALUES
   state query rot QUERY-VALUES! ;

: SELECT-QUERY ( ^syntax -- n )
   {: state :}
   state N-SELECT NEW-QUERY {: query:n :}
   state K-SELECT EXPECT
   state query PROJECTION state query WHERE-GROUP
   state query MODIFIERS state query TAIL-VALUES query ;

: ASK-QUERY ( ^syntax -- n )
   {: state :}
   state N-ASK NEW-QUERY {: query:n :}
   state K-ASK EXPECT
   state query WHERE-GROUP
   state query MODIFIERS state query TAIL-VALUES query ;

\ The rewrite of a query form this endpoint drops, or the forms to start with.
: FORM-FIX ( ^syntax -- str )
   {: state :}
   state K-CONSTRUCT IS? if
      s" write SELECT ?s ?p ?o WHERE { ... } to read the triples"
      exit
   then
   state K-DESCRIBE IS? if
      s" write SELECT ?p ?o WHERE { <iri> ?p ?o } to read what is said about <iri>"
      exit
   then s" start the query with SELECT or ASK" ;

: QUERY-FORM ( ^syntax -- n )
   {: state :}
   state K-SELECT IS? if state SELECT-QUERY exit then
   state K-ASK IS? if state ASK-QUERY exit then
   state s" SELECT or ASK" state FORM-FIX REJECT ;

\ The fix of text after the query: a modifier out of order, a stray token
\ before a list's end, else the rest; a rejected token is neither.
: END-FIX ( ^syntax -- str )
   {: state :}
   s" remove the text from here on" {: rest:str :}
   state SYNTAX-CURRENT TOKEN-REJECTED @ if rest exit then
   state TOKEN$ MODIFIER? if
      s" write GROUP BY, HAVING, ORDER BY, LIMIT and OFFSET in that order, each once"
      exit
   then
   state SYNTAX-NEXT TOKEN-REJECTED @ if rest exit then
   state NEXT-TOKEN$ LIST-END? if s" remove it" exit then
   rest ;

\ Lexes and parses the query, without validating it.
: READ-QUERY ( ^syntax -- )
   {: state :}
   state LEX state PROLOGUE
   state QUERY-FORM state SYNTAX-ROOT !
   state END? 0= if
      state s" the end of the query" state END-FIX REJECT
   then ;

\ Node n's children, 0 for none: three walked on their own, then the next:
\ a list's tail, a query's trailing VALUES, else child a, a chain's long side.
: NODE-PARTS ( ^syntax n -- n n n n )
   {: state node:n :}
   state node NODE-K {: kind:n :}
   kind TERM-KIND? if 0 0 0 0 exit then
   state node NODE-A@ state node NODE-B@ {: a:n b:n :}
   state node NODE-C@ state node NODE-D@ {: c:n d:n :}
   kind N-LIST = if a c d b exit then
   kind N-SELECT = kind N-ASK = or if b a d state node QUERY-VALUES@ exit then
   b c d a ;

: +FLAG ( ^syntax n n -- )
   {: state node:n f:n :}
   state node state node NODE-FLAGS@ f or NODE-FLAGS! ;

\ Flags f node top and each node after it through last on the walk
\ NODE-PARTS goes on, unless last is 0; f if it flagged them, else 0.
: FLAG-THROUGH ( ^syntax n n n -- n )
   {: state top:n last:n f:n :}
   last 0= if 0 exit then
   top begin
      state over f +FLAG
      dup last <> while
      state swap NODE-PARTS nip nip nip
   repeat drop f ;

\ Whether a part of node n is flagged f.
: PARTS-FLAGGED? ( ^syntax n n -- bool )
   {: state node:n f:n :}
   state node NODE-PARTS {: one:n two:n three:n next:n :}
   false
   one 0<> if state one NODE-FLAGS@ f and 0<> or then
   two 0<> if state two NODE-FLAGS@ f and 0<> or then
   three 0<> if state three NODE-FLAGS@ f and 0<> or then
   next 0<> if state next NODE-FLAGS@ f and 0<> or then ;

\ Whether nested query n, run in place, runs an aggregate call that
\ builds: the call's parts, which the query's own parts hold, are flagged.
: AGGREGATES-BUILD? ( ^syntax n -- bool )
   {: state node:n :}
   state node NODE-K N-SELECT <> if false exit then
   false state node QUERY-AGGREGATES begin dup 0<> while
      {: list:n :}
      state list NODE-A@ {: agg:n :}
      state agg BUILDS? or
      state agg F-BUILDS PARTS-FLAGGED? or
      state list NODE-B@
   repeat drop ;

\ Node if flags hold f, else last.
: HIT ( n n n n -- n )
   {: last:n node:n flags:n f:n :}
   flags f and 0<> if node else last then ;

\ Flags F-VOLATILE each volatile call at or below top and F-BUILDS each
\ building call, but not by its own query's aggregate calls; the flags top got.
: FLAG-CALLS ( ^syntax n -- n )
   {: state top:n :}
   0 0 top begin dup 0<> while
      {: volatile:n builds:n node:n :}
      state node NODE-PARTS {: one:n two:n three:n next:n :}
      state one RECURSE state two RECURSE or
      state three RECURSE or
      state node VOLATILE-CALL? if F-VOLATILE or then
      state node AGGREGATE-CALL? if
         \ Its call builds nothing here: the rest is walked on its own.
         state next RECURSE or F-VOLATILE and
         volatile node rot F-VOLATILE HIT builds 0
      else
         state node BUILDS? state node AGGREGATES-BUILD? or
         if F-BUILDS or then {: flags:n :}
         volatile node flags F-VOLATILE HIT
         builds node flags F-BUILDS HIT next
      then
   repeat drop {: volatile:n builds:n :}
   state top volatile F-VOLATILE FLAG-THROUGH
   state top builds F-BUILDS FLAG-THROUGH or ;

: SLICED? ( ^syntax n -- bool )
   {: state query:n :}
   false state query NODE-D@ begin dup 0<> while
      {: list:n :} state state list NODE-A@ NODE-K {: kind:n :}
      kind N-LIMIT = kind N-OFFSET = or or state list NODE-B@
   repeat drop ;

\ Whether a call of the list, all aggregates, is not COUNT: its value can
\ depend on the order its rows are read in.
: ORDERED-IN? ( ^syntax n -- bool )
   {: state list:n :}
   list begin dup 0<> while
      {: each:n :}
      state state each NODE-A@ OP-COUNT OP? 0= if true exit then
      state each NODE-B@
   repeat drop false ;

\ Flags F-ORDERED on each node at or below top where it holds; whether it
\ flagged any.
: FLAG-ORDERED ( ^syntax n -- bool )
   {: state top:n :}
   false top begin dup 0<> while
      {: node:n :}
      state node NODE-K {: kind:n :}
      kind TERM-KIND? if exit then
      state node NODE-PARTS {: one:n two:n three:n next:n :}
      state one RECURSE state two RECURSE or state three RECURSE or
      kind N-SELECT = if
         \ The next, its trailing VALUES, holds no query.
         state node SLICED? or
         state state node QUERY-AGGREGATES ORDERED-IN? or
         dup if state node F-ORDERED +FLAG then or 0
      else
         dup if state node F-ORDERED +FLAG then or next
      then
   repeat drop ;

\ Flags F-REPEATED conjunct e, no `&&`, where it is one with a FILTER of whole
\ or a conjunct of seen, which takes it otherwise; whether it is.
: CONJUNCT-REPEAT? ( ^syntax ^seen-set ^seen-set n -- bool )
   {: state whole:^ seen:^ e:n :}
   state e HEADED? 0= if false exit then
   state e EXPRESSION-HASH {: h:n :}
   state whole e h SEEN-IN? state seen e h SEEN-IN? or
   dup if state e F-REPEATED +FLAG else seen e h +SEEN then ;

\ SPINE's list and node of e's `&&` chain.
: CONJUNCTS ( ^syntax n -- nullable<link> n )
   {: state e:n :}
   state SYNTAX-WORK @ ARENA:ALLOCATOR {: al:^ :}
   NULLABLE:NONE e begin state over OP-AND OP? while
      {: list node:n :}
      al [type] link ALLOC:NEW {: at:^ :}
      node at LINK-NODE !  list at LINK-NEXT !
      at NULLABLE:SOME state node NODE-A@
   repeat ;

\ CONJUNCT-REPEAT? of each conjunct of e's `&&` chain, from the first, and
\ flags F-REPEATED each `&&` both of whose operands are; whether e is.
: CONJUNCT-REPEATS ( ^syntax ^seen-set ^seen-set n -- bool )
   {: state whole:^ seen:^ e:n :}
   state e CONJUNCTS {: spine first:n :}
   state whole seen first CONJUNCT-REPEAT?
   spine begin NEXT-LINK while
      {: left:bool rest node:n :}
      state whole seen state node NODE-B@ RECURSE left and
      dup if state node F-REPEATED +FLAG then rest
   repeat 2drop ;

\ Flags F-REPEATED each HEADED? FILTER of the group one with an earlier
\ one; seen keeps the first of each.
: WHOLE-REPEATS ( ^syntax ^seen-set n -- )
   {: state seen:^ group:n :}
   state group NODE-A@ begin dup 0<> while
      {: list:n :} state list NODE-A@ {: part:n :}
      state part NODE-K N-FILTER = if
         state part NODE-A@ {: e:n :}
         state e HEADED? if
            state seen e SEEN? if state e F-REPEATED +FLAG then
         then
      then state list NODE-B@
   repeat drop ;

\ Runs CONJUNCT-REPEATS on each `&&` FILTER of the group not F-REPEATED,
\ each chain's conjuncts in a set of its own.
: FILTERS-REPEAT ( ^syntax ^seen-set ^ARENA:arena n -- )
   {: state whole:^ work:^ group:n :}
   state group NODE-A@ begin dup 0<> while
      {: list:n :} state list NODE-A@ {: part:n :}
      state part NODE-K N-FILTER = if
         state part NODE-A@ {: e:n :}
         state e OP-AND OP?
         state e NODE-FLAGS@ F-REPEATED and 0= and if
            work ARENA:MARK {: mark:n :}
            state whole work ARENA:ALLOCATOR SEEN-SET-IN e CONJUNCT-REPEATS drop
            work mark ARENA:CUT
         then
      then state list NODE-B@
   repeat drop ;

\ Flags F-REPEATED each HEADED? FILTER one with an earlier one, and each
\ conjunct one with a FILTER of it alone or an earlier conjunct of its chain.
: GROUP-REPEATS ( ^syntax ^ARENA:arena n -- )
   {: state work:^ group:n :}
   work ARENA:MARK {: mark:n :}
   work ARENA:ALLOCATOR SEEN-SET-IN {: whole:^ :}
   state whole group WHOLE-REPEATS
   state whole work group FILTERS-REPEAT  work mark ARENA:CUT ;

: FLAG-REPEATS ( ^syntax -- )
   {: state :}
   state SYNTAX-FILTERED @ {: groups:^ :}
   state SYNTAX-WORK @ {: work:^ :}
   groups VEC:COUNT 0 ?do state work groups i VEC:AT @ GROUP-REPEATS loop ;

\ The term interns' slots live in the syntax's work arena: the constants
\ are named from them before it is reset.
: PARSE-SYNTAX ( ^syntax -- )
   {: state :}
   state READ-QUERY
   state SYNTAX-ROOT @ {: root:n :}
   state root QUERY-SCOPE drop
   \ The nodes a compile adds call nothing; an N-SELECT among them is
   \ neither sliced nor ordered.
   state SYNTAX-FLAG-CALLS @ if state root FLAG-CALLS drop then
   state root FLAG-ORDERED drop
   state FLAG-REPEATS ;

: PARSE-IN ( str ^ARENA:arena -- ^syntax )
   SYNTAX-NEW dup PARSE-SYNTAX ;

: INSTALL-PARSER ( -- )
   ['] SELECT-QUERY is SUBQUERY ;

INSTALL-PARSER

;package
