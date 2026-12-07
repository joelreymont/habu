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

\ Whether the current token may follow a projected item: another item,
\ FROM, WHERE or the pattern's {.
: PROJECTION-FOLLOWS? ( ^syntax -- bool )
   {: state :}
   state TOKEN-K T-VAR = state s" (" IS$ or
   state s" FROM" IS$ or state s" WHERE" IS$ or
   state s" {" IS$ or ;

: PROJECTION ( ^syntax n -- )
   {: state query:n :}
   state s" DISTINCT" ACCEPT$ if
      state query F-DISTINCT NODE-FLAGS!
   else state s" REDUCED" ACCEPT$ drop then
   state s" *" IS$ if
      state query state SYNTAX-CURSOR @ QUERY-STAR!
      state NEXT-TOKEN
      state query state query NODE-FLAGS@ F-STAR + NODE-FLAGS! exit
   then
   0 begin
      state TOKEN-K T-VAR = state s" (" IS$ or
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
   {: t:str :}
   t s" GROUP" STR:=CI  t s" HAVING" STR:=CI or
   t s" ORDER" STR:=CI or  t s" LIMIT" STR:=CI or
   t s" OFFSET" STR:=CI or ;

\ Whether the token text may follow a modifier's list: a modifier, VALUES
\ or the end of the query, which is empty.
: LIST-END? ( str -- bool )
   {: t:str :}
   t STR:LEN 0=  t s" VALUES" STR:=CI or  t MODIFIER? or ;

: MODIFIER-END? ( ^syntax -- bool )
   {: state :} state TOKEN$ LIST-END? state s" }" IS$ or ;

: GROUP-EXPRESSION ( ^syntax [ ^syntax -- bool ] -- n )
   {: state follows :}
   state SYNTAX-CURSOR @ {: start:n :}
   state s" (" ACCEPT$ if
      state 0 follows EXPRESSION {: expression:n :}
      state s" AS" ACCEPT$ if
         state T-VAR s" a variable" [: s" )" IS$ ;] REQUIRE-KIND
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

: GROUP-BY ( ^syntax n -- n )
   {: state query:n :}
   state s" BY" EXPECT$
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
   state N-GROUPBY expressions UNARY-NODE ;

: HAVING-EXPRESSIONS ( ^syntax -- n )
   {: state :}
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
   state N-HAVING expressions UNARY-NODE ;

: ORDER-BY ( ^syntax -- n )
   {: state :}
   state s" BY" ACCEPT$ 0= if state state MODIFIER-END? NO-BY then
   0 begin
      state ORDER-START?
   while
      state [: dup ORDER-START? swap MODIFIER-END? or ;]
      ORDER-CONDITION state swap rot CONS
   repeat
   dup 0= if state state MODIFIER-END? NO-ORDER then
   state swap REVERSE ;

: READ-SLICE ( ^syntax n -- n )
   {: state kind:n :}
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
   state kind ADD-NODE {: node:n :}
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
   state list state state kind READ-SLICE 0 CONS CONCAT-LISTS ;

: MODIFIERS ( ^syntax n -- )
   {: state query:n :}
   state s" GROUP" ACCEPT$ if
      state state query GROUP-BY 0 CONS
   else 0 then
   state s" HAVING" ACCEPT$ if
      state HAVING-EXPRESSIONS state swap rot CONS
   then state swap REVERSE
   state s" ORDER" ACCEPT$ if
      state swap state ORDER-BY CONCAT-LISTS
   then
   state s" LIMIT" ACCEPT$ if
      state swap N-LIMIT ADD-SLICE
      state s" OFFSET" ACCEPT$ if
         state swap N-OFFSET ADD-SLICE
      then
   else state s" OFFSET" ACCEPT$ if
      state swap N-OFFSET ADD-SLICE
      state s" LIMIT" ACCEPT$ if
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
   state s" FROM" IS$ if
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
   state s" WHERE" ACCEPT$ 0= state s" {" IS$ 0= and if
      state s" WHERE or {" state WHERE-FIX REJECT
   then state GROUP-PATTERN state query rot NODE-B! ;

: TAIL-VALUES ( ^syntax n -- )
   {: state query:n :}
   state s" VALUES" ACCEPT$ 0= if exit then
   state [: dup END? swap s" }" IS$ or ;] VALUES
   state query rot QUERY-VALUES! ;

: SELECT-QUERY ( ^syntax -- n )
   {: state :}
   state N-SELECT NEW-QUERY {: query:n :}
   state s" SELECT" EXPECT$
   state query PROJECTION state query WHERE-GROUP
   state query MODIFIERS state query TAIL-VALUES query ;

: ASK-QUERY ( ^syntax -- n )
   {: state :}
   state N-ASK NEW-QUERY {: query:n :}
   state query WHERE-GROUP
   state query MODIFIERS state query TAIL-VALUES query ;

\ The rewrite of a query form this endpoint drops, or the forms to start with.
: FORM-FIX ( ^syntax -- str )
   {: state :}
   state s" CONSTRUCT" IS$ if
      s" write SELECT ?s ?p ?o WHERE { ... } to read the triples"
      exit
   then
   state s" DESCRIBE" IS$ if
      s" write SELECT ?p ?o WHERE { <iri> ?p ?o } to read what is said about <iri>"
      exit
   then s" start the query with SELECT or ASK" ;

: QUERY-FORM ( ^syntax -- n )
   {: state :}
   state s" SELECT" IS$ if state SELECT-QUERY exit then
   state s" ASK" ACCEPT$ if state ASK-QUERY exit then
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
   kind N-IRI >= kind N-UNDEF <= and if 0 0 0 0 exit then
   state node NODE-A@ state node NODE-B@ {: a:n b:n :}
   state node NODE-C@ state node NODE-D@ {: c:n d:n :}
   kind N-LIST = if a c d b exit then
   kind N-SELECT = if b a d state node QUERY-VALUES@ exit then
   b c d a ;

\ Whether the node is a call whose value can be longer than any one of
\ its arguments.
: BUILDS? ( ^syntax n -- bool )
   {: state node:n :}
   state node NODE-K N-CALL <> if false exit then
   state node
   s" CONCAT REPLACE UCASE LCASE ENCODE_FOR_URI IRI URI GROUP_CONCAT"
   CALL-IN? ;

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

\ Flags F-REPEATED each conjunct of e's `&&` chain one with a conjunct
\ seen holds and each `&&` both of whose operands are; whether e is.
: CONJUNCT-REPEATS ( ^syntax ^VEC:vector<hashed> n -- bool )
   {: state seen:^ e:n :}
   state e s" &&" INFIX? if
      state seen state e NODE-A@ RECURSE
      state seen state e NODE-B@ RECURSE and
   else
      state e HEADED? 0= if false exit then
      state seen e SEEN?
   then
   dup if state e F-REPEATED +FLAG then ;

\ Flags F-REPEATED each HEADED? FILTER of the group one with an earlier
\ one; seen keeps the first of each.
: WHOLE-REPEATS ( ^syntax ^VEC:vector<hashed> n -- )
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

\ Runs CONJUNCT-REPEATS on each `&&` FILTER of the group not F-REPEATED;
\ seen keeps no chain's conjuncts.
: FILTERS-REPEAT ( ^syntax ^VEC:vector<hashed> n -- )
   {: state seen:^ group:n :}
   state group NODE-A@ begin dup 0<> while
      {: list:n :} state list NODE-A@ {: part:n :}
      state part NODE-K N-FILTER = if
         state part NODE-A@ {: e:n :}
         state e s" &&" INFIX?
         state e NODE-FLAGS@ F-REPEATED and 0= and if
            seen VEC:COUNT {: before:n :}
            state seen e CONJUNCT-REPEATS drop
            seen before VEC:RESIZE
         then
      then state list NODE-B@
   repeat drop ;

\ Flags F-REPEATED each HEADED? FILTER one with an earlier one, and each
\ conjunct one with a FILTER of it alone or an earlier conjunct of its chain.
: GROUP-REPEATS ( ^syntax ^ARENA:arena n -- )
   {: state work:^ group:n :}
   work ARENA:MARK {: mark:n :}
   work ARENA:ALLOCATOR 0 [type] hashed VEC:NEW {: seen:^ :}
   state seen group WHOLE-REPEATS
   state seen group FILTERS-REPEAT  work mark ARENA:CUT ;

\ Runs GROUP-REPEATS on each group at or below top.
: TREE-REPEATS ( ^syntax ^ARENA:arena n -- )
   {: state work:^ top:n :}
   top begin dup 0<> while
      {: node:n :}
      state node NODE-PARTS {: one:n two:n three:n next:n :}
      state work one RECURSE
      state work two RECURSE
      state work three RECURSE
      state node NODE-K N-GROUP = if state work node GROUP-REPEATS then
      next
   repeat drop ;

\ A CUT keeps a chunk the seen vectors grew into: in a child of the work
\ arena, its release unmaps that chunk before the compile's peak.
: FLAG-REPEATS ( ^syntax n -- )
   {: state top:n :}
   state SYNTAX-WORK @ ARENA:NEW-IN {: work:^ :}
   state work top TREE-REPEATS  work ARENA:RELEASE ;

\ The term interns' slots live in the syntax's work arena: the constants
\ are named from them before it is reset.
: PARSE-IN ( str ^ARENA:arena -- ^syntax )
   SYNTAX-NEW {: state :}
   state READ-QUERY
   state SYNTAX-ROOT @ {: root:n :}
   state root QUERY-SCOPE drop
   \ The nodes a compile adds call nothing.
   state root FLAG-CALLS drop
   state root FLAG-REPEATS
   state ;

: INSTALL-PARSER ( -- )
   ['] SELECT-QUERY is SUBQUERY ;

INSTALL-PARSER

;package
