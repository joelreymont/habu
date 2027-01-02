\ Precedence parsing of SPARQL expressions into syntax nodes; nothing is
\ evaluated here.
\
\ A call's clauses each follow a `;`, and only GROUP_CONCAT takes any. On
\ another call, a SEPARATOR or ORDER rejects at the call, any other token
\ after a `;` at the `;`: replace it with , before a token that starts an
\ expression, else remove the ; and what follows it up to ). A SEPARATOR
\ or ORDER with no `;` before it rejects there: on GROUP_CONCAT with
\ expected ;, write ; here, but with expected ) a SEPARATOR in or after an
\ ORDER BY condition, in a call with none, write SEPARATOR before ORDER
\ BY, and an ORDER after the conditions of an ORDER BY, write the
\ conditions in one ORDER BY; a SEPARATOR in a call with one, with
\ expected ) after ORDER BY, else ; or ), remove the second SEPARATOR,
\ its = and its string.
\ GROUP_CONCAT's state is none, separated (it has SEPARATOR) or
\ ordered (it has ORDER BY, SEPARATOR or not). "At ;" rejects at the `;`,
\ every other rejection at the token after it:
\   ) or ;     any state: at ;, expected ), remove the ;
\   SEPARATOR  none: read `= string`, go separated; separated: expected
\              ORDER, remove the ;, the second SEPARATOR, its = and its
\              string; ordered: expected ), the same if it has one, else
\              write SEPARATOR before ORDER BY
\   ORDER      none, separated: read BY and the conditions, go ordered,
\              else expected BY: before a condition write BY here,
\              before ;, SEPARATOR, ORDER, ) or the end write BY and
\              the variables to order by after ORDER, else replace it
\              with BY; ordered: expected ), write the conditions in
\              one ORDER BY
\   other      none: expected SEPARATOR or ORDER, write ORDER here before
\              BY, SEPARATOR before =; separated: expected ORDER, at =
\              remove the ;, its = and its string, write ORDER here
\              before BY; none or separated, else at ;, expected ),
\              remove the ; and what follows it up to ); ordered:
\              expected ), at = with SEPARATOR at ; remove the ;, its =
\              and its string, at = without write SEPARATOR before the
\              =, then move SEPARATOR, the = and its string before ORDER
\              BY, else at ; remove the ;

require src/lib/sparql/terms.f
require src/lib/sparql/syntax.f
require src/lib/sparql/segs.f
require src/lib/sparql/iri.f
require src/lib/fmt.f
require src/lib/sparql/lex.f
require src/core/rejection.f
require src/lib/siphash.f
require src/lib/vector.f

package SPARQL
private

defer EXPRESSION ( ^syntax n [ ^syntax -- bool ] -- n )
defer GROUP-PATTERN ( ^syntax -- n )
defer ORDER-CONDITION ( ^syntax [ ^syntax -- bool ] -- n )

\ Row n is number n, at most 255: a class tested as a range is adjacent
\ rows, and the builtins are the rows OP-STR to OP-GROUP-CONCAT.
1 OP-BITS nip lshift TYPED-BUFFER OP-KINDS n
1 OP-BITS nip lshift TYPED-BUFFER OP-NAMES str
1 OP-BITS nip lshift TYPED-BUFFER OP-IDS n  \ the id of each row's name
128 SPELLINGS + TYPED-BUFFER ID-OPS n  \ the builtin row of each id, 0 for none
variable OPS
0 OPS !

\ Rejects the row past the numbers a node's op holds.
: ROW-REJECT ( str -- )
   {: name:str :}
   s" E-BAD-DECLARATION" REJECTION:OPEN
   s" `" REJECTION:EMIT-STR  name REJECTION:EMIT-STR
   s" ` is row " REJECTION:EMIT-STR  OPS @ 1+ REJECTION:EMIT-U
   s" , more than the " REJECTION:EMIT-STR
   1 OP-BITS nip lshift 1- REJECTION:EMIT-U
   s"  a node's op holds" REJECTION:EMIT-STR
   name REJECTION:AT  s" one row too many" REJECTION:EMIT-STR
   REJECTION:HELP
   s" widen OP-BITS in src/lib/sparql/syntax.f" REJECTION:EMIT-STR
   EXIT-STATUS:REJECTED REJECTION:STOP ;

: OP-ROW ( n str -- n )
   {: kind:n name:str :}
   OPS @ 1+ {: op:n :}
   op 1 OP-BITS nip lshift = if name ROW-REJECT then
   kind op OP-KINDS !  name op OP-NAMES !  name ID-OF op OP-IDS !
   op OPS ! op ;

N-CALL s" STR" OP-ROW constant OP-STR
N-CALL s" LANG" OP-ROW constant OP-LANG
N-CALL s" LANGMATCHES" OP-ROW constant OP-LANGMATCHES
N-CALL s" DATATYPE" OP-ROW constant OP-DATATYPE
N-CALL s" BOUND" OP-ROW constant OP-BOUND
N-CALL s" IRI" OP-ROW constant OP-IRI
N-CALL s" URI" OP-ROW constant OP-URI
N-CALL s" RAND" OP-ROW constant OP-RAND
N-CALL s" ABS" OP-ROW constant OP-ABS
N-CALL s" CEIL" OP-ROW constant OP-CEIL
N-CALL s" FLOOR" OP-ROW constant OP-FLOOR
N-CALL s" ROUND" OP-ROW constant OP-ROUND
N-CALL s" CONCAT" OP-ROW constant OP-CONCAT
N-CALL s" SUBSTR" OP-ROW constant OP-SUBSTR
N-CALL s" STRLEN" OP-ROW constant OP-STRLEN
N-CALL s" REPLACE" OP-ROW constant OP-REPLACE
N-CALL s" UCASE" OP-ROW constant OP-UCASE
N-CALL s" LCASE" OP-ROW constant OP-LCASE
N-CALL s" ENCODE_FOR_URI" OP-ROW constant OP-ENCODE-FOR-URI
N-CALL s" CONTAINS" OP-ROW constant OP-CONTAINS
N-CALL s" STRSTARTS" OP-ROW constant OP-STRSTARTS
N-CALL s" STRENDS" OP-ROW constant OP-STRENDS
N-CALL s" STRBEFORE" OP-ROW constant OP-STRBEFORE
N-CALL s" STRAFTER" OP-ROW constant OP-STRAFTER
N-CALL s" YEAR" OP-ROW constant OP-YEAR
N-CALL s" MONTH" OP-ROW constant OP-MONTH
N-CALL s" DAY" OP-ROW constant OP-DAY
N-CALL s" HOURS" OP-ROW constant OP-HOURS
N-CALL s" MINUTES" OP-ROW constant OP-MINUTES
N-CALL s" SECONDS" OP-ROW constant OP-SECONDS
N-CALL s" TIMEZONE" OP-ROW constant OP-TIMEZONE
N-CALL s" TZ" OP-ROW constant OP-TZ
N-CALL s" NOW" OP-ROW constant OP-NOW
N-CALL s" UUID" OP-ROW constant OP-UUID
N-CALL s" STRUUID" OP-ROW constant OP-STRUUID
N-CALL s" MD5" OP-ROW constant OP-MD5
N-CALL s" SHA256" OP-ROW constant OP-SHA256
N-CALL s" SHA384" OP-ROW constant OP-SHA384
N-CALL s" SHA512" OP-ROW constant OP-SHA512
N-CALL s" COALESCE" OP-ROW constant OP-COALESCE
N-CALL s" IF" OP-ROW constant OP-IF
N-CALL s" STRLANG" OP-ROW constant OP-STRLANG
N-CALL s" STRDT" OP-ROW constant OP-STRDT
N-CALL s" SAMETERM" OP-ROW constant OP-SAMETERM
N-CALL s" ISIRI" OP-ROW constant OP-ISIRI
N-CALL s" ISURI" OP-ROW constant OP-ISURI
N-CALL s" ISBLANK" OP-ROW constant OP-ISBLANK
N-CALL s" ISLITERAL" OP-ROW constant OP-ISLITERAL
N-CALL s" ISNUMERIC" OP-ROW constant OP-ISNUMERIC
N-CALL s" REGEX" OP-ROW constant OP-REGEX
N-CALL s" COUNT" OP-ROW constant OP-COUNT
N-CALL s" SUM" OP-ROW constant OP-SUM
N-CALL s" MIN" OP-ROW constant OP-MIN
N-CALL s" MAX" OP-ROW constant OP-MAX
N-CALL s" AVG" OP-ROW constant OP-AVG
N-CALL s" SAMPLE" OP-ROW constant OP-SAMPLE
N-CALL s" GROUP_CONCAT" OP-ROW constant OP-GROUP-CONCAT
N-CALL s" EXISTS" OP-ROW constant OP-EXISTS
N-CALL s" NOT EXISTS" OP-ROW constant OP-NOT-EXISTS
N-UNARY s" !" OP-ROW constant OP-NOT
N-UNARY s" +" OP-ROW constant OP-POSITIVE
N-UNARY s" -" OP-ROW constant OP-NEGATE
N-BINARY s" ||" OP-ROW constant OP-OR
N-BINARY s" &&" OP-ROW constant OP-AND
N-BINARY s" =" OP-ROW constant OP-EQ
N-BINARY s" !=" OP-ROW constant OP-NE
N-BINARY s" <" OP-ROW constant OP-LT
N-BINARY s" <=" OP-ROW constant OP-LE
N-BINARY s" >" OP-ROW constant OP-GT
N-BINARY s" >=" OP-ROW constant OP-GE
N-BINARY s" IN" OP-ROW constant OP-IN
N-BINARY s" NOT IN" OP-ROW constant OP-NOT-IN
N-BINARY s" +" OP-ROW constant OP-ADD
N-BINARY s" -" OP-ROW constant OP-SUBTRACT
N-BINARY s" *" OP-ROW constant OP-MULTIPLY
N-BINARY s" /" OP-ROW constant OP-DIVIDE
N-PATH s" ^" OP-ROW constant OP-INVERSE
N-PATH s" !" OP-ROW constant OP-NEGATED-SET
N-PATH s" *" OP-ROW constant OP-ZERO-OR-MORE
N-PATH s" +" OP-ROW constant OP-ONE-OR-MORE
N-PATH s" ?" OP-ROW constant OP-ZERO-OR-ONE
N-PATH s" |" OP-ROW constant OP-ALTERNATIVE
N-PATH s" /" OP-ROW constant OP-SEQUENCE

: FILL-ID-OPS ( -- )
   OP-GROUP-CONCAT 1+ OP-STR do i  i OP-IDS @ ID-OPS ! loop ;
FILL-ID-OPS

\ The number of the kind's operator or builtin the name spells in any case;
\ 0 if none.
: OP-OF ( n str -- n )
   TEXT-ID {: kind:n id:n :}
   OPS @ 1+ 1 ?do
      i OP-IDS @ id =  i OP-KINDS @ kind =  and if i unloop exit then
   loop 0 ;

: OP? ( ^syntax n n -- bool )
   {: state node:n op:n :} state node NODE-OP@ op = ;

: OPERATOR-NODE ( ^syntax n str n n n -- n )
   {: state kind:n text:str left:n right:n at:n :}
   state kind at PLACED-NODE {: node:n :}
   state node left NODE-A!  state node right NODE-B!
   state node text TEXT!
   state node kind text OP-OF NODE-OP! node ;

\ The name in the space-separated list that the text spells in any case;
\ empty if none.
: LISTED ( str str -- str )
   {: list:str text:str :}
   list str> {: names size:n :}
   0 begin dup size < while
      {: start:n :}
      names start + size start - >str 32 CHAR-OFF {: width:n :}
      names start + width >str {: name:str :}
      text name STR:=CI if name exit then
      start width + 1+
   repeat drop s" " ;

: LISTS? ( str str -- bool ) LISTED str> nip 0<> ;

: BUILTIN? ( ^syntax -- bool ) CURRENT-ID ID-OPS @ 0<> ;

\ Whether operator number op is a builtin call's.
: BUILTIN-OP? ( n -- bool ) OP-STR OP-GROUP-CONCAT BETWEEN? ;

\ Whether node n is a call that gives a new value at each call.
: VOLATILE-CALL? ( ^syntax n -- bool )
   NODE-OP@ {: op:n :}
   op OP-RAND =  op OP-UUID OP-STRUUID BETWEEN? or ;

\ Whether the node is a call whose value can be longer than any one of
\ its arguments.
: BUILDS? ( ^syntax n -- bool )
   NODE-OP@ {: op:n :}
   op OP-CONCAT =  op OP-REPLACE OP-ENCODE-FOR-URI BETWEEN? or
   op OP-IRI OP-URI BETWEEN? or  op OP-GROUP-CONCAT = or ;

: CALL-ARITY ( ^syntax n -- n n )
   NODE-OP@ {: op:n :}
   op OP-RAND =  op OP-NOW OP-STRUUID BETWEEN? or if 0 0 exit then
   op OP-CONCAT =  op OP-COALESCE = or if 0 MEM-MAX-N exit then
   op OP-IF = if 3 3 exit then
   op OP-SUBSTR =  op OP-REGEX = or if 2 3 exit then
   op OP-REPLACE = if 3 4 exit then
   op OP-LANGMATCHES =  op OP-CONTAINS OP-STRAFTER BETWEEN? or
   op OP-STRLANG OP-SAMETERM BETWEEN? or if 2 2 exit then
   1 1 ;

\ `= string` after a call's SEPARATOR, stored in call n.
: CALL-SEPARATOR ( ^syntax n -- )
   {: state call:n :}
   state [char] = EXPECT
   state T-STRING s" a string"
      [: dup [char] ; IS? swap [char] ) IS? or ;] REQUIRE-KIND
   state STRING-TOKEN state call rot NODE-B! ;

: FILL-TERM ( -- )
   S-TERM {: s:n :}
   s T-VAR +KIND-SET  s T-IRI +KIND-SET  s T-NAME +KIND-SET
   s T-STRING +KIND-SET  s T-INTEGER +KIND-SET
   s T-DECIMAL +KIND-SET  s T-DOUBLE +KIND-SET  s K-TRUE +ID-SET
   s K-FALSE +ID-SET ;
FILL-TERM

\ Whether a term other than a blank node starts at the current token.
: TERM? ( ^syntax -- bool )
   {: state :} state S-TERM KIND-ANY? state S-TERM IS-ANY? or ;

: FILL-EXPRESSION-START ( -- )
   S-EXPRESSION-START {: s:n :}
   128 SPELLINGS + 0 do
      i ID-OPS @ 0<> if s i +ID-SET then
   loop
   s T-BNODE +KIND-SET  s K-NOT +ID-SET  s K-EXISTS +ID-SET
   s K-BNODE +ID-SET  s K-SHA1 +ID-SET  s [char] ( +ID-SET
   s [char] ! +ID-SET  s [char] + +ID-SET  s [char] - +ID-SET ;
FILL-EXPRESSION-START

S-TERM S-EXPRESSION-START or constant EXPRESSION-START-SETS

\ Whether an expression, a blank node, BNODE or SHA1 starts at the current
\ token: PRIMARY names a fix of its own for the three.
: EXPRESSION-START? ( ^syntax -- bool )
   {: state :}
   state EXPRESSION-START-SETS KIND-ANY?
   state EXPRESSION-START-SETS IS-ANY? or ;

: FILL-ORDER-START ( -- )
   S-ORDER-START {: s:n :}
   s K-ASC +ID-SET  s K-DESC +ID-SET ;
FILL-ORDER-START

EXPRESSION-START-SETS S-ORDER-START or constant ORDER-START-SETS

\ Whether an ORDER BY condition starts at the current token.
: ORDER-START? ( ^syntax -- bool )
   {: state :}
   state EXPRESSION-START-SETS KIND-ANY?
   state ORDER-START-SETS IS-ANY? or ;

: FILL-CLAUSE-WORD ( -- )
   S-CLAUSE-WORD {: s:n :}
   s K-SEPARATOR +ID-SET  s K-ORDER +ID-SET ;
FILL-CLAUSE-WORD

\ Whether the current token is SEPARATOR or ORDER, which begin a clause.
: CLAUSE-WORD? ( ^syntax -- bool )
   S-CLAUSE-WORD IS-ANY? ;

: FILL-CONDITION-FOLLOWS ( -- )
   S-CONDITION-FOLLOWS {: s:n :}
   s [char] ; +ID-SET  s [char] ) +ID-SET ;
FILL-CONDITION-FOLLOWS

\ Whether the current token may follow a condition of a call's ORDER BY:
\ another condition, a clause, ; or ).
: CONDITION-FOLLOWS? ( ^syntax -- bool )
   {: state :}
   state EXPRESSION-START-SETS KIND-ANY?
   state ORDER-START-SETS S-CLAUSE-WORD or S-CONDITION-FOLLOWS or
   IS-ANY? or ;

128 SPELLINGS + TYPED-BUFFER RANKS n  \ the precedence of each id, 0 for none

: FILL-RANKS ( -- )
   1 K-|| RANKS !  2 K-&& RANKS !
   3 [char] = RANKS !  3 K-!= RANKS !  3 [char] < RANKS !  3 [char] > RANKS !
   3 K-<= RANKS !  3 K->= RANKS !  3 K-IN RANKS !  3 K-NOT RANKS !
   4 [char] + RANKS !  4 [char] - RANKS !
   5 [char] * RANKS !  5 [char] / RANKS ! ;
FILL-RANKS

\ The precedence of the operator the text spells, 0 for none.
: OPERATOR-RANK ( str -- n ) TEXT-ID RANKS @ ;

: PRECEDENCE ( ^syntax -- n )
   CURRENT-ID RANKS @ ;

: FILL-TERM-FOLLOWS ( -- )
   S-TERM-FOLLOWS {: s:n :}
   128 SPELLINGS + 0 do
      i RANKS @ 0<> if s i +ID-SET then
   loop
   s [char] ) +ID-SET  s [char] , +ID-SET  s [char] ; +ID-SET
   s K-AS +ID-SET ;
FILL-TERM-FOLLOWS

\ The text of the token at decoded offset n, empty at the end or for a
\ rejected token; a scan.
: TOKEN-AT$ ( ^syntax n -- str )
   LEX-AT {: token :}
   token TOKEN-REJECTED @ if s" " exit then
   token TOKEN-TEXT @ ;

\ The decoded offset of the token after the closer of the bracket at
\ offset n, else that of the end or of a rejected token; a scan.
: PAST-GROUP ( ^syntax n -- n )
   {: state j:n :}
   0 j begin
      state over LEX-AT {: token :}
      token SCAN-END? if nip exit then
      drop token TOKEN-TEXT @ BRACKET +
      state SYNTAX-POSITION @ over 0= if nip exit then
   again ;

\ The decoded offset of the token after the operand at the current
\ token: past the group it opens or the arguments of the call it names,
\ else the next; a scan.
: OPERAND-END ( ^syntax -- n )
   {: state :}
   state SYNTAX-CURSOR @ {: at:n :}
   state state SYNTAX-NEXT TOKEN-OFFSET {: next:n :}
   state TOKEN$ BRACKET 1 = if state at PAST-GROUP exit then
   state NEXT-TOKEN$ s" (" STR:= if state next PAST-GROUP exit then
   next ;

\ Rejects an operand at the current token where ) is expected and an
\ operator follows it: the fix writes an operator before it.
: CONTINUED-OPERAND ( ^syntax -- )
   {: state :}
   state EXPRESSION-START? 0= if exit then
   state [: state state OPERAND-END TOKEN-AT$ OPERATOR-RANK ;] SCANNING
   0<> if state s" )" s" write an operator here" REJECT then ;

\ Whether the current token may follow a term in an expression.
: TERM-FOLLOWS? ( ^syntax -- bool )
   S-TERM-FOLLOWS IS-ANY? ;

\ The ) of a call, a list or a parenthesized expression inside an
\ expression; w is what else the construct takes there, empty for
\ nothing. The quotation tests whether the current token may follow what
\ holds the expression; a token that may follow a term may follow the ).
\ Where w is not empty, an operand an operator follows asks for one.
: CLOSE-NESTED ( ^syntax str [ ^syntax -- bool ] -- )
   {: state w:str follows :}
   w STR:LEN 0<> if state CONTINUED-OPERAND then
   state w [: dup follows execute swap TERM-FOLLOWS? or ;]
   CLOSE-PAREN ;

\ The ) of a condition or an ORDER BY or GROUP BY expression in
\ parentheses, which an operator may continue.
: CLOSE-OPERATION ( ^syntax [ ^syntax -- bool ] -- )
   {: state follows :}
   state CONTINUED-OPERAND
   state s" an operator" follows CLOSE-PAREN ;

\ Whether two nodes are one variable, or constants that are one term.
: SAME-NODE? ( ^syntax n n -- bool )
   {: state a:n b:n :}
   state a NODE-K {: k:n :}
   state b NODE-K k <> if false exit then
   k N-VAR = if state a NODE-VALUE@ state b NODE-VALUE@ = exit then
   k N-BNODE = if state a b ONE-NAME? exit then
   a b = ;

\ `||` is idempotent, so `x IN (a, a)` is `x IN (a)`. A repeat read as the
\ newest node is given back: no node holds it.
: +IN-MEMBER ( ^syntax n n -- n )
   {: state member:n list:n :}
   list 0<> if
      state member state list NODE-A@ SAME-NODE? if
         state SYNTAX-NODES @ {: nodes:^ :}
         nodes SEG-COUNT 1- member = if nodes [type] node SEG-DROP then
         list exit
      then
   then state member list CONS ;

\ Expressions separated by commas, each joined to the list by the second
\ quotation; most is the most the construct takes.
: EXPRESSIONS ( ^syntax n [ ^syntax -- bool ] [ ^syntax n n -- n ] -- n )
   {: state most:n follows add :}
   0 begin
      state 0 follows EXPRESSION state swap rot add execute
      state [char] , TAKE? 0=
   until {: list:n :}
   state [char] ) IS? 0=  state EXPRESSION-START? and if
      state list LIST-LENGTH most >= if
         state CONTINUED-OPERAND
         state s" )" s" remove it" REJECT
      then state s" , or )" s" write , here" REJECT
   then state list REVERSE ;

: ARGUMENTS ( ^syntax [ ^syntax -- bool ] -- n )
   {: state follows :}
   state [char] ) TAKE? if 0 exit then
   state MEM-MAX-N follows [: +IN-MEMBER ;] EXPRESSIONS
   state s" an operator" follows CLOSE-NESTED ;

\ Rejects a SEPARATOR at the current token, after or in the ORDER BY of
\ a call that has none.
: LATE-SEPARATOR ( ^syntax -- )
   {: state :}
   state K-SEPARATOR IS? if
      state s" )" s" write SEPARATOR before ORDER BY" REJECT
   then ;

\ Rejects an `=` at the current token, after a `;` after the ORDER BY of
\ a call that has no SEPARATOR.
: LATE-EQUALS ( ^syntax -- )
   {: state :}
   state [char] = IS? if
      state s" )"
      s" write SEPARATOR before the =, then move SEPARATOR, the = and its string before ORDER BY"
      REJECT
   then ;

\ Whether the current token may follow an ORDER BY condition of a call
\ without SEPARATOR, rejecting a SEPARATOR there.
: UNSEPARATED-FOLLOWS? ( ^syntax -- bool )
   {: state :}
   state LATE-SEPARATOR  state CONDITION-FOLLOWS? ;

\ What may follow an ORDER BY condition of call n.
: ORDER-FOLLOWS ( ^syntax n -- [ ^syntax -- bool ] )
   NODE-B@ 0= if [: UNSEPARATED-FOLLOWS? ;] exit then
   [: CONDITION-FOLLOWS? ;] ;

\ Rejects the current token where ORDER BY has no condition: the fix
\ writes the variables before it when the flag says it may follow them,
\ else puts them in its place.
: NO-ORDER ( ^syntax bool -- )
   {: state after:bool :}
   s" a variable or expression to order by" {: x:str :}
   after state END? or if
      state x s" write the variables to order by after ORDER BY" REJECT
   then state x s" replace it with the variables to order by" REJECT ;

\ Rejects the current token after an ORDER without BY: the fix writes BY
\ before a condition, BY and a condition before the end or a token the
\ flag says may follow the conditions, else puts BY in its place.
: NO-BY ( ^syntax bool -- )
   {: state after:bool :}
   state ORDER-START? if state s" BY" s" write BY here" REJECT then
   after state END? or if
      state s" BY"
      s" write BY and the variables to order by after ORDER" REJECT
   then state s" BY" s" BY" REPLACE-WITH ;

\ A call's ORDER BY conditions in written order, up to SEPARATOR, ORDER or
\ a token no condition starts with.
: CALL-ORDER ( ^syntax n -- )
   {: state call:n :}
   state K-BY TAKE? 0= if
      state state CONDITION-FOLLOWS? NO-BY
   then
   state call ORDER-FOLLOWS {: follows :}
   0 begin
      state ORDER-START?
   while
      state follows ORDER-CONDITION
      state swap rot CONS
   repeat
   dup 0= if state state CONDITION-FOLLOWS? NO-ORDER then
   state call NODE-B@ 0= if state LATE-SEPARATOR then
   state swap REVERSE state call rot NODE-C! ;

: REJECT-IRI-CALL ( ^syntax n str -- )
   {: state call:n fix:str :}
   state call s" arguments without *, SEPARATOR or ORDER BY" fix
   REJECT-NODE ;

\ Rejects the `;` before the current token with the fix.
: REJECT-AT-SEMICOLON ( ^syntax str -- )
   {: state fix:str :}
   state state PREVIOUS-AT s" )" fix REJECT-TOKEN ;

: REJECT-SEMICOLON ( ^syntax -- )
   s" remove the ;" REJECT-AT-SEMICOLON ;

\ Rejects the `;` before the current token, which starts no clause.
: REMOVE-CLAUSE ( ^syntax -- )
   s" remove the ; and what follows it up to )" REJECT-AT-SEMICOLON ;

\ The fix of the clause at the current token, SEPARATOR or ORDER, in a
\ call that cannot take it.
: CLAUSE-FIX ( ^syntax -- str )
   K-SEPARATOR IS? if
      s" remove any ;, SEPARATOR, its = and its string"
   else s" remove any ;, ORDER BY and its conditions" then ;

\ Rejects the current token in call n, which takes no clause. What holds
\ the call first rejects a clause word it rejects wherever it stands.
: NO-CLAUSES ( ^syntax n [ ^syntax -- bool ] -- )
   {: state call:n follows :}
   state EXPRESSION-START? if
      state state PREVIOUS-AT s" , or )" s" replace it with ,"
         REJECT-TOKEN
   then
   state CLAUSE-WORD? 0= if state REMOVE-CLAUSE then
   state follows execute drop
   state CLAUSE-FIX {: fix:str :}
   state call NODE-OP@ BUILTIN-OP? 0= if state call fix REJECT-IRI-CALL then
   state K-SEPARATOR IS? if
      state call s" GROUP_CONCAT, the only function that takes SEPARATOR"
         fix REJECT-NODE
   then
   state call s" GROUP_CONCAT, the only function that takes ORDER BY"
      fix REJECT-NODE ;

\ The fix of a SEPARATOR in a call that has one.
: SEPARATOR-FIX ( -- str )
   s" remove the ;, the second SEPARATOR, its = and its string" ;

\ Rejects the token after a `;`, which is not ORDER, in a call with
\ SEPARATOR and no ORDER BY.
: SEPARATED-CLAUSE ( ^syntax -- )
   {: state :}
   state K-SEPARATOR IS? if
      state s" ORDER" SEPARATOR-FIX REJECT
   then
   state [char] = IS? if
      state s" ORDER" s" remove the ;, its = and its string" REJECT
   then
   state K-BY IS? if state s" ORDER" s" write ORDER here" REJECT then
   state REMOVE-CLAUSE ;

\ Rejects an ORDER at the current token in a call that has its ORDER BY.
: SECOND-ORDER ( ^syntax -- )
   {: state :}
   state K-ORDER IS? if
      state s" )" s" write the conditions in one ORDER BY" REJECT
   then ;

\ Rejects the token after a `;` in call n, which has its ORDER BY.
: ORDERED-CLAUSE ( ^syntax n -- )
   {: state call:n :}
   state call NODE-B@ 0= if
      state LATE-SEPARATOR  state LATE-EQUALS
   then
   state K-SEPARATOR IS? if state s" )" SEPARATOR-FIX REJECT then
   state SECOND-ORDER
   state [char] = IS? if
      state s" remove the ;, its = and its string" REJECT-AT-SEMICOLON
   then state REJECT-SEMICOLON ;

\ Reads or rejects the clause after a `;` in call n by the file header's table.
: CLAUSE ( ^syntax n [ ^syntax -- bool ] -- )
   {: state call:n follows :}
   state call OP-GROUP-CONCAT OP? 0= if
      state call follows NO-CLAUSES
   then
   state [char] ) IS? state [char] ; IS? or if state REJECT-SEMICOLON then
   state call NODE-C@ 0<> if state call ORDERED-CLAUSE then
   state K-ORDER TAKE? if state call CALL-ORDER exit then
   state call NODE-B@ 0<> if state SEPARATED-CLAUSE then
   state K-SEPARATOR TAKE? if state call CALL-SEPARATOR exit then
   state K-BY IS? if
      state s" SEPARATOR or ORDER" s" write ORDER here" REJECT
   then
   state [char] = IS? if
      state s" SEPARATOR or ORDER" s" write SEPARATOR here" REJECT
   then state REMOVE-CLAUSE ;

\ Rejects a SEPARATOR with no `;` before it at the current token in call
\ n, which has one.
: SECOND-SEPARATOR ( ^syntax n -- )
   {: state call:n :}
   state K-SEPARATOR IS? 0=  state call NODE-B@ 0=  or if exit then
   state  state call NODE-C@ 0<> if s" )" else s" ; or )" then
   s" remove the second SEPARATOR, its = and its string" REJECT ;

\ Rejects the SEPARATOR or ORDER at the current token, with no `;` before
\ it, in call n by the file header.
: UNSEPARATED-CLAUSE ( ^syntax n [ ^syntax -- bool ] -- )
   {: state call:n follows :}
   state call OP-GROUP-CONCAT OP? if
      state call NODE-C@ 0<> if state SECOND-ORDER then
      state call SECOND-SEPARATOR
      state [char] ; EXPECT
   then state call follows NO-CLAUSES ;

\ The `; SEPARATOR = string` and `; ORDER BY` clauses of call n, by the file
\ header's table; the quotation tests what may follow the call.
: CALL-CLAUSES ( ^syntax n [ ^syntax -- bool ] -- )
   {: state call:n follows :}
   begin
      state CLAUSE-WORD? if state call follows UNSEPARATED-CLAUSE then
      state [char] ; TAKE?
   while state call follows CLAUSE repeat ;

\ What call n takes before its ): nothing after * or a clause, else an
\ operator.
: CALL-REST ( ^syntax n -- str )
   {: state call:n :}
   state call NODE-FLAGS@ F-STAR and 0<>
   state call NODE-B@ 0<> or  state call NODE-C@ 0<> or
   if s" " exit then s" an operator" ;

\ The most arguments call n takes.
: CALL-MOST ( ^syntax n -- n )
   {: state call:n :}
   state call NODE-OP@ BUILTIN-OP? 0= if MEM-MAX-N exit then
   state call CALL-ARITY nip ;

: CALL-ARGUMENTS ( ^syntax n [ ^syntax -- bool ] -- )
   {: state call:n follows :}
   state K-DISTINCT TAKE? if
      state call F-DISTINCT NODE-FLAGS!
   then
   state [char] * TAKE? if
      state call state call NODE-FLAGS@ F-STAR + NODE-FLAGS!
   else
      state [char] ) TAKE? if exit then
      state state call CALL-MOST follows [: CONS ;] EXPRESSIONS
      state call rot NODE-A!
   then
   state call follows CALL-CLAUSES
   state state call CALL-REST follows CLOSE-NESTED ;

: AGGREGATE? ( ^syntax n -- bool )
   NODE-OP@ OP-COUNT OP-GROUP-CONCAT BETWEEN? ;

: EXISTS-CALL? ( ^syntax n -- bool )
   NODE-OP@ OP-EXISTS OP-NOT-EXISTS BETWEEN? ;

\ The value of e where it is the literal true or false, and whether it is;
\ "1"^^xsd:boolean and the other lexical forms are left to the runtime.
: BOOLEAN-VALUE ( ^syntax n -- bool bool )
   {: state e:n :}
   state e NODE-K N-LITERAL <> if false false exit then
   state e NODE-A@ {: d:n :}
   d 0= if false false exit then
   state d KNOWN-BOOLEAN KNOWN-IRI? 0= if false false exit then
   state e TEXT$ s" true" STR:= if true true exit then
   false state e TEXT$ s" false" STR:= ;

\ The EXISTS call test e is, and whether e holds where that group has
\ no solution; 0 and false for any other test.
: WHOLE-EXISTS ( ^syntax n -- n bool )
   {: state e:n :}
   state e EXISTS-CALL? 0= if 0 false exit then
   e state e OP-NOT-EXISTS OP? ;

: CALL-COUNT ( ^syntax n -- n )
   {: state call:n :}
   state state call NODE-A@ LIST-LENGTH ;

: ARGUMENT@ ( ^syntax n n -- n )
   {: state call:n index:n :}
   state call NODE-A@
   index 0 ?do state swap NODE-B@ loop state swap NODE-A@ ;

\ The argument counts a call takes, as `n arguments` or `n or m arguments`.
: ARITY-TEXT ( ^syntax n n -- str )
   {: state least:n most:n :}
   state s" " least FMT:INT$ JOIN$ {: text:str :}
   least most <> if
      state state text s"  or " JOIN$ most FMT:INT$ JOIN$
   else text then {: count:str :}
   state count
   most 1 = least most = and if s"  argument" else s"  arguments" then
   JOIN$ ;

\ `call NAME with <count>` for call node n.
: ARITY-FIX ( ^syntax n str -- str )
   {: state call:n count:str :}
   state s" call " state call TEXT$ JOIN$
   state swap s"  with " JOIN$ state swap count JOIN$ ;

\ The decoded offset of the last token from offset a that starts before
\ offset b; a scan.
: LAST-BEFORE ( ^syntax n n -- n )
   {: state a:n b:n :}
   a begin
      state over PAST-TOKEN dup b <
   while nip repeat drop ;

\ Rejects call n's one argument over its text; the parser is past the
\ call's ).
: REJECT-ARGUMENT ( ^syntax n str str -- )
   {: state call:n x:str f:str :}
   state PREVIOUS-AT {: close:n :}
   state state state call NODE-TOKEN@ PAST-TOKEN PAST-TOKEN
      {: start:n :}
   state start close LAST-BEFORE state swap LEX-FROM
   state LEX-ONE state start x f REJECT-SPAN ;

: CHECK-CALL ( ^syntax n -- )
   {: state call:n :}
   state call NODE-OP@ BUILTIN-OP? 0= if
      state call NODE-FLAGS@ F-STAR and 0<> if
         state call s" remove the *" REJECT-IRI-CALL
      then exit
   then
   state call NODE-FLAGS@ {: flags:n :}
   flags F-STAR and 0<> if
      state call OP-COUNT OP? 0= if
         state call s" COUNT, the only function that takes *"
            s" replace * with the arguments" REJECT-NODE
      then exit
   then
   flags F-DISTINCT and 0<> if
      state call AGGREGATE? 0= if
         state call s" an aggregate before (DISTINCT"
            s" remove DISTINCT" REJECT-NODE
      then
   then
   state call CALL-ARITY {: least:n most:n :}
   state call CALL-COUNT least most BETWEEN? 0= if
      state least most ARITY-TEXT {: count:str :}
      state call count state call count ARITY-FIX REJECT-NODE
   then
   state call OP-BOUND OP? if
      state state call NODE-A@ NODE-A@ {: argument:n :}
      state argument NODE-K N-VAR <> if
         state call s" a variable" s" pass BOUND a variable"
            REJECT-ARGUMENT
      then
   then ;

\ Reads the brackets of call n, the parser past its name.
: CALL-BRACKETS ( ^syntax n [ ^syntax -- bool ] -- )
   {: state call:n follows :}
   state PREVIOUS-AT state call rot NODE-TOKEN!
   state [char] ( EXPECT state call follows CALL-ARGUMENTS
   state call CHECK-CALL ;

\ A call of the builtin the text names.
: READ-CALL ( ^syntax str [ ^syntax -- bool ] -- n )
   {: state text:str follows :}
   text TEXT-ID ID-OPS @ {: op:n :}
   state N-CALL op OP-NAMES @ TEXT-NODE {: call:n :}
   state call op NODE-OP!
   state call VOLATILE-CALL? state call BUILDS? or if
      true state SYNTAX-FLAG-CALLS !
   then
   state call follows CALL-BRACKETS call ;

\ A call of the function the IRI node names: its op is 0 and its b the node,
\ set last, as an aggregate's b is its separator while its brackets are read.
: READ-FUNCTION ( ^syntax n [ ^syntax -- bool ] -- n )
   {: state name:n follows :}
   state N-CALL ADD-NODE {: call:n :}
   state call follows CALL-BRACKETS
   state call name NODE-B! call ;

: READ-EXISTS ( ^syntax bool n -- n )
   {: state negative:bool at:n :}
   state K-EXISTS EXPECT
   state GROUP-PATTERN {: group:n :}
   true state SYNTAX-EXISTS !
   state N-CALL
   negative if s" NOT EXISTS" else s" EXISTS" then
   group 0 at OPERATOR-NODE ;

: DROPPED-CALL ( ^syntax -- )
   {: state :}
   state K-BNODE IS? if
      state s" a function this endpoint provides"
         s" bind a variable instead: a query cannot make blank nodes"
         REJECT
   then
   state K-SHA1 IS? if
      state s" a function this endpoint provides" s" use SHA256"
         REJECT
   then ;

\ Rejects the current token, which starts no operand. What holds the
\ expression first rejects a token it rejects wherever it stands: a
\ SEPARATOR in an ORDER BY condition of a call without one.
: NO-OPERAND ( ^syntax [ ^syntax -- bool ] -- )
   {: state follows :}
   state follows execute drop
   state EXPRESSION-TERM TERM-EXAMPLE state TERM-FOLLOWS? MISSING ;

: ATOM ( ^syntax [ ^syntax -- bool ] -- n )
   {: state follows :}
   state SYNTAX-CURSOR @ {: at:n :}
   state SIGNED-NUMBER? if state SIGNED-NUMBER exit then
   state [char] ( TAKE? if
      state 0 follows EXPRESSION
      state s" an operator" follows CLOSE-NESTED exit
   then
   state K-NOT TAKE? if state true at READ-EXISTS exit then
   state K-EXISTS IS? if state false at READ-EXISTS exit then
   state TOKEN-K T-WORD = if
      state DROPPED-CALL
      state TOKEN$ {: text:str :}
      state BUILTIN? if
         state NEXT-TOKEN state text follows READ-CALL exit
      then
   then
   state TOKEN-K T-BNODE = if
      state EXPRESSION-TERM
         s" replace the blank node with a variable" REJECT
   then
   state TERM? 0= if state follows NO-OPERAND then
   state [: TERM-FOLLOWS? ;] READ-TERM {: term:n :}
   state term NODE-K N-IRI = state [char] ( IS? and if
      state term follows READ-FUNCTION
   else term then ;

\ Turns EXISTS call e into the opposite call in place: no node holds e yet.
: OPPOSITE-EXISTS ( ^syntax n -- n )
   {: state e:n :}
   state e OP-EXISTS OP? if OP-NOT-EXISTS else OP-EXISTS then
   {: op:n :}
   state e op OP-NAMES @ TEXT!  state e op NODE-OP! e ;

\ Unary operator text before value; `!` before an EXISTS call is the
\ opposite call, so no reader meets `!` over one.
: UNARY ( ^syntax str n n -- n )
   {: state text:str value:n at:n :}
   text s" !" STR:= state value EXISTS-CALL? and if
      state value OPPOSITE-EXISTS {: call:n :}
      state call at NODE-TOKEN! call exit
   then
   state N-UNARY text value 0 at OPERATOR-NODE ;

\ Longest-token parsing makes -01 a literal and - 01 an expression.
\ The grammar permits one unary operator before a primary expression.
: PRIMARY ( ^syntax [ ^syntax -- bool ] -- n )
   {: state follows :}
   state SIGNED-NUMBER? if state SIGNED-NUMBER exit then
   state [char] ! IS? state [char] + IS? or
   state [char] - IS? or if
      state SYNTAX-CURSOR @ {: at:n :}
      state TOKEN$ {: text:str :} state NEXT-TOKEN
      state follows ATOM {: value:n :}
      state text value at UNARY
   else state follows ATOM then ;

\ `=` or `!=` between an EXISTS call and the literal true or false is that
\ call or its opposite, as an EXISTS is never unbound nor an error.
: INFIX ( ^syntax n n [ ^syntax -- bool ] -- n )
   {: state left:n precedence:n follows :}
   state SYNTAX-CURSOR @ {: at:n :}
   state K-NOT TAKE? if
      state K-IN EXPECT state [char] ( EXPECT
      state follows ARGUMENTS {: right:n :}
      state N-BINARY s" NOT IN" left right at OPERATOR-NODE exit
   then
   state K-IN TAKE? if
      state [char] ( EXPECT state follows ARGUMENTS
      {: right:n :}
      state N-BINARY s" IN" left right at OPERATOR-NODE exit
   then
   state TOKEN$ {: text:str :} state NEXT-TOKEN
   state precedence 1+ follows EXPRESSION {: right:n :}
   text s" !=" STR:= {: ne:bool :}
   ne text s" =" STR:= or if
      state left EXISTS-CALL? if left right else right left then
      {: call:n other:n :}
      state call EXISTS-CALL? if
         state other BOOLEAN-VALUE if
            ne xor if call else state call OPPOSITE-EXISTS then exit
         then drop
      then
   then
   state N-BINARY text left right at OPERATOR-NODE ;

: READ-EXPRESSION ( ^syntax n [ ^syntax -- bool ] -- n )
   {: state minimum:n follows :}
   state NEST
   state follows PRIMARY false
   begin
      state PRECEDENCE dup 0<> swap minimum >= and
   while
      {: left:n compared:bool :}
      state PRECEDENCE {: precedence:n :}
      precedence 3 = compared and if
         state s" one comparison per operand pair"
            s" put the first comparison in parentheses" REJECT
      then
      state left precedence follows INFIX
      compared precedence 3 = or
   repeat drop state UNNEST ;

: ENCLOSE-CONDITION ( ^syntax n -- )
   {: state start:n :}
   state start s" a condition in parentheses or a function call"
      s" put the condition in parentheses" REJECT-TOKEN ;

\ Whether an operator is the current token: a NOT before EXISTS starts a
\ condition of its own.
: AT-OPERATOR? ( ^syntax -- bool )
   {: state :}
   state PRECEDENCE 0= if false exit then
   state K-NOT IS? 0= if true exit then
   state state state SYNTAX-NEXT TOKEN-OFFSET THROW-CUT
   state NEXT-TOKEN$ s" EXISTS" STR:=CI 0= ;

\ Rejects an operator after the condition that starts at decoded offset
\ start: an expression is a condition only in parentheses.
: WHOLE-CONDITION ( ^syntax n -- )
   {: state start:n :}
   state AT-OPERATOR? if state start ENCLOSE-CONDITION then ;

: CONSTRAINT ( ^syntax [ ^syntax -- bool ] -- n )
   {: state follows :}
   state SYNTAX-CURSOR @ {: start:n :}
   state [char] ( TAKE? if
      state 0 follows EXPRESSION
      state follows CLOSE-OPERATION
      state start WHOLE-CONDITION exit
   then
   state [char] ! IS? {: negated:bool :}
   state follows PRIMARY
   dup state swap NODE-K N-CALL <> negated or if
      state start ENCLOSE-CONDITION
   then
   state start WHOLE-CONDITION ;

\ A variable condition of ORDER BY or GROUP BY.
: VAR-CONDITION ( ^syntax -- n )
   {: state :}
   state SYNTAX-CURSOR @ {: start:n :}
   state READ-VAR state start WHOLE-CONDITION ;

: READ-ORDER-CONDITION ( ^syntax [ ^syntax -- bool ] -- n )
   {: state follows :}
   state SYNTAX-CURSOR @ {: start:n :}
   state K-ASC IS? state K-DESC IS? or if
      state K-DESC IS? if F-DESC else 0 then
         {: flags:n :}
      state NEXT-TOKEN state [char] ( EXPECT
      state 0 follows EXPRESSION {: expression:n :}
      state follows CLOSE-OPERATION
      state N-ORDER expression UNARY-NODE {: node:n :}
      state node flags NODE-FLAGS! node
   else
      state TOKEN-K T-VAR = if state VAR-CONDITION
      else state follows CONSTRAINT then
      state N-ORDER rot UNARY-NODE
   then {: node:n :}
   state node start NODE-TOKEN! node ;

\ `(E AS ?v)`, its node's text E's source from its first token to its
\ last.
: ALIAS ( ^syntax [ ^syntax -- bool ] -- n )
   {: state follows :}
   state SYNTAX-CURSOR @ {: open:n :}
   state [char] ( EXPECT
   state SYNTAX-CURRENT TOKEN-TEXT @ str> drop {: from :}
   state 0 follows EXPRESSION {: value:n :}
   state SYNTAX-PREVIOUS TOKEN-TEXT @ str> + {: past :}
   state K-AS EXPECT
   state T-VAR s" a variable" [: [char] ) IS? ;] REQUIRE-KIND
   state READ-VAR {: name:n :}
   state s" " follows CLOSE-PAREN
   state N-ALIAS value name BINARY-NODE {: alias:n :}
   state alias open NODE-TOKEN!
   state alias  from past from - >str  TEXT!  alias ;

: NUMBER-NAMED? ( ^syntax n n -- bool )
   {: state node:n k:n :}
   state node NODE-K N-VAR = if state node NODE-VALUE@ k = exit then false ;

\ Node n's variable number, 0 when it is no variable.
: VARIABLE-NUMBER ( ^syntax n -- n )
   {: state node:n :}
   state node NODE-K N-VAR = if state node NODE-VALUE@ else 0 then ;

\ SAME-NODE? of a and b, given a's VARIABLE-NUMBER: a caller comparing a
\ variable a with many nodes reads a once.
: SAME-AS? ( ^syntax n n n -- bool )
   {: state a:n number:n b:n :}
   number 0= if state a b SAME-NODE? exit then
   state b number NUMBER-NAMED? ;

: HEADED? ( ^syntax n -- bool )
   {: state node:n :}
   state node NODE-K {: k:n :}
   k N-CALL = k N-UNARY = or k N-BINARY = or
   k N-LIST = or k N-ORDER = or 0= if false exit then
   state node VOLATILE-CALL? 0= ;

\ Whether nodes a and b of one kind are one head by text and flags; a node
\ that is not HEADED? is one with no other.
: SAME-HEAD? ( ^syntax n n -- bool )
   {: state a:n b:n :}
   state a HEADED? 0= if false exit then
   state a TEXT$ state b TEXT$ STR:=
   state a NODE-FLAGS@ state b NODE-FLAGS@ = and ;

\ A HEADED? node's parts, 0 for none: two of a depth the parser bounds, then
\ the one that may be as deep as the query is long: a list's tail, else child a.
: HEAD-PARTS ( ^syntax n -- n n n )
   {: state node:n :}
   state node NODE-A@ state node NODE-B@ {: a:n b:n :}
   state node NODE-K N-LIST = if a 0 b exit then
   b state node NODE-C@ a ;

\ Whether expressions a and b are one: one term, or one head over parts that
\ are one.
: SAME-EXPRESSION? ( ^syntax n n -- bool )
   {: state x:n y:n :}
   x y begin {: a:n b:n :}
      a b = if true exit then
      a 0= b 0= or if false exit then
      state a NODE-K {: k:n :}
      state b NODE-K k <> if false exit then
      k TERM-KIND? if state a b SAME-NODE? exit then
      state a b SAME-HEAD? 0= if false exit then
      state a HEAD-PARTS {: a1:n a2:n a3:n :}
      state b HEAD-PARTS {: b1:n b2:n b3:n :}
      state a1 b1 RECURSE 0= if false exit then
      state a2 b2 RECURSE 0= if false exit then
      a3 b3
   again ;

\ Absorbs expression e, or 0, so that expressions SAME-EXPRESSION? finds one
\ absorb the same words; a head's op follows its text.
: ABSORB-EXPRESSION ( ^syntax ^SIPHASH:state n -- )
   {: state sip e:n :}
   e begin dup 0<> while {: each:n :}
      state each NODE-K {: k:n :}
      sip k SIPHASH:ABSORB-WORD
      k N-VAR = if sip state each NODE-VALUE@ SIPHASH:ABSORB-WORD exit then
      k N-BNODE = if exit then
      k TERM-KIND? state each HEADED? 0= or if
         sip each SIPHASH:ABSORB-WORD exit
      then
      sip state each NODE-OP@ SIPHASH:ABSORB-WORD
      sip state each NODE-FLAGS@ SIPHASH:ABSORB-WORD
      k N-LIST = if
         state sip state each NODE-A@ RECURSE  state each NODE-B@
      else
         state sip state each NODE-B@ RECURSE
         state sip state each NODE-C@ RECURSE  state each NODE-A@
      then
   repeat drop sip -1 SIPHASH:ABSORB-WORD ;

\ A digest that only filters what SAME-EXPRESSION? settles; keyed, as
\ crafted expressions of one digest would each be compared with all the others.
: EXPRESSION-HASH ( ^syntax n -- n )
   {: state e:n :}
   state SYNTAX-NAMES INTERNS-HASH {: sip :}
   state sip e ABSORB-EXPRESSION sip SIPHASH:FINISH ;

\ An expression and its EXPRESSION-HASH.
STRUCTURE hashed DERIVE addr FIELD node n FIELD digest n ;STRUCTURE

\ Expressions no two of which are one, in the order seen.
STRUCTURE seen-set DERIVE addr
   FIELD entries ^VEC:vector<hashed>
   FIELD index nullable<VEC:vector<u32>>  \ by digest, once past the scan
;STRUCTURE

: SEEN-SET-IN ( ^ALLOC:allocator -- ^seen-set )
   {: al:^ :}
   al [type] seen-set ALLOC:NEW {: seen:^ :}
   al 0 [type] hashed VEC:NEW seen SEEN-SET-ENTRIES !
   NULLABLE:NONE seen SEEN-SET-INDEX ! seen ;

\ Entry k of seen, from 1.
: SEEN-ENTRY ( ^seen-set n -- ^hashed )
   1- swap SEEN-SET-ENTRIES @ swap VEC:AT ;

\ Whether entry k of seen, from 1, has digest h and is one with e.
: SEEN-ENTRY? ( ^syntax ^seen-set n n n -- bool )
   {: state seen:^ e:n h:n k:n :}
   seen k SEEN-ENTRY {: x:^ :}
   x HASHED-DIGEST @ h <> if false exit then
   state x HASHED-NODE @ e SAME-EXPRESSION? ;

\ Whether seen holds an expression one with e, whose digest is h.
: SEEN-IN? ( ^syntax ^seen-set n n -- bool )
   {: state seen:^ e:n h:n :}
   seen SEEN-SET-INDEX @ seen SEEN-SET-ENTRIES @ VEC:COUNT h
   [: state swap seen swap e swap h swap SEEN-ENTRY? ;] FIND-ENTRY 0<> ;

\ Past 8 expressions an index costs least, measured at 2 to 48 of them.
8 constant SEEN-SCAN-MOST

\ Adds e, whose digest is h and which seen lacks.
: +SEEN ( ^seen-set n n -- )
   {: seen:^ e:n h:n :}
   seen SEEN-SET-ENTRIES @ {: v:^ :}
   v VEC:PUSH {: x:^ :} e x HASHED-NODE ! h x HASHED-DIGEST !
   v VEC:COUNT SEEN-SCAN-MOST <= if exit then
   seen SEEN-SET-INDEX v VEC:ALLOCATOR v VEC:COUNT h
   [: seen swap SEEN-ENTRY HASHED-DIGEST @ ;] INDEX-NEWEST ;

\ Whether seen holds an expression one with e; adds e if not.
: SEEN? ( ^syntax ^seen-set n -- bool )
   {: state seen:^ e:n :}
   state e EXPRESSION-HASH {: h:n :}
   state seen e h SEEN-IN? if true exit then
   seen e h +SEEN false ;

: INSTALL-EXPRESSION ( -- )
   ['] READ-EXPRESSION is EXPRESSION
   ['] READ-ORDER-CONDITION is ORDER-CONDITION ;

INSTALL-EXPRESSION

;package
