\ An expression has two SQL forms, a term (JSONB) and a test (an SQL
\ boolean), NULL in either for an error; a FILTER and HAVING hold its test,
\ all else its term. A boolean-valued expression is written as its test, and
\ its term is sparql.boolean of it; any other is written as its term, and its
\ test is sparql.ebv of it. CASE and COALESCE keep SPARQL's selected terms
\ and short-circuiting. A SPARQL function is `sparql.` and the parser's name
\ for it, one of a fixed list, in lower case.
\
\ CONTAINS, STRSTARTS and STRENDS of two native texts, each a string
\ operand that compares natively, STR of a natively bound variable whose
\ shape holds IRIs alone or literals alone (its text column, else its
\ term's `value`), or LCASE, UCASE or CONCAT of native texts, are SQL's
\ own, which the planner estimates: with a literal second argument
\ `LIKE` its text with `\`, `%` and `_` escaped, of a column, STR or
\ literal COLLATE "pg_unicode_fast" or its lower or upper, as a trigram
\ index on them is declared; else strpos, starts_with, and LIKE of the
\ escaped text.
\ REGEX of a text column or such a STR with literal pattern and flags,
\ the pattern ASCII, is `~` of it COLLATE "pg_unicode_fast" and
\ sparql.regex_operand of them, which the planner computes once and a
\ trigram index on it serves; under LC_CTYPE C such an index misses rows
\ for a non-ASCII cased letter, so any other REGEX is the generic call.
\ LCASE and UCASE are lower and upper COLLATE "pg_unicode_fast", CONCAT `||`,
\ each NULL where an argument is. An argument holding them is built so only
\ where its bound (a column's or STR's bytes, a literal's, three times an
\ LCASE's or UCASE's argument's, the sum of CONCAT's arguments') is within
\ the share of the byte limit, so no value it builds passes it; else it is
\ the generic call's, which fails with SQLSTATE 54000 where it does.
\ LIKE's LCASE or UCASE of a column, STR or literal has no bound: it
\ enters no answer, is at most three times its argument, and a per-row
\ error would bar the index. Each part is written at most three times
\ however deep the calls nest.
\ Native texts carry no language tag, so the two are compatible; a tagged
\ argument stays generic.
\
\ An expression's value is a binding: a variable's own, a constant's, or
\ a computed one. STR of such a variable and LCASE, UCASE or CONCAT of
\ native texts are values of the store's first root shape holding
\ strings, written as their native text; their term is that shape's
\ `out` of it, and a comparison, a text test, an ORDER BY or a binding
\ reads them as a column of it. Any other computed value, and one of a
\ store with no such root, is GENERIC, its term the generic call's; a
\ text test reads native text with or without that root. Where the store
\ has it, STR of a variable bound to several columns is split as below.
\ SUBSTR of a native string whose start, at least 1, and length are
\ integer literals of an int4 is `substring` of it in its root. xsd:integer
\ of a native number is its `trunc`, of a native string the integer its
\ text spells as sparql.cast reads it, trimmed and within sparql.numeric's
\ 16,383 bytes, else NULL, the string written twice: each a value of the
\ store's first root shape holding numbers.
\ IF and COALESCE choose among their arguments' values where each is
\ native or a variable over native columns and they read no second such
\ variable: in one root a value of it, IF's CASE of its branches or
\ COALESCE's coalesce; in several a GENERIC value with a column per root,
\ each the CASE of the arguments' values there, NULL in an argument with
\ none, COALESCE's testing each argument bound. An IF whose test the
\ holds below settle where its variable is always bound is its branch.
\
\ isIRI, isURI, isBlank, isLiteral, isNumeric, DATATYPE, LANG, and
\ DATATYPE = or != an IRI, of a natively bound variable are answered from
\ its shape's `holds` where that settles them, NULL where it is unbound;
\ DATATYPE of literals of several datatypes, none a string's, is built
\ from its term's `datatype`. `=`, `!=`, IN and NOT IN of a term and IRIs
\ are JSONB's own: an IRI equals a term only where it is that term.
\
\ A use of a variable bound to several columns, at most one set in a row,
\ is split at its outermost kind test, DATATYPE, LANG, text test,
\ sameTerm, comparison or IN that is NULL wherever the variable is unbound
\ and reads no EXISTS, aggregate or second such variable: a CASE with an arm
\ per column the use reads natively, the use with the variable bound to
\ that column, and an ELSE of the use over the COALESCE of the other
\ columns' terms, none where no column is left. It reads a column natively
\ where its text with the column differs from its text with the column's
\ term; a use that reads none natively is written over the COALESCE of
\ every term. BOUND of the variable tests the columns.

require src/lib/sparql/store.f
require src/lib/sparql/emit-plan.f
require src/lib/sparql/emit-parameter.f
require src/lib/sparql/emit-binding.f
require src/lib/sparql/emit-triple.f
require src/lib/sparql/emit-filter.f
require src/lib/sparql/emit-alias.f
require src/lib/sparql/emit-fold.f
require src/lib/sparql/statement.f
require src/lib/sparql/write.f
require src/lib/sparql/syntax.f
require src/lib/sparql/iri.f
require src/lib/vector.f
require src/lib/sparql/expression.f

package SPARQL
private

\ The expressions, each written by q, comma separated.
: EACH+ ( ^plan n [ ^plan n -- ] -- )
   {: plan expressions:n q :} plan TREE {: state :}
   expressions begin dup 0<> while
      {: list:n :}
      plan state list NODE-A@ q execute
      state list NODE-B@ dup 0<> if plan s" ," SQL+ then
   repeat drop ;

: EXPRESSIONS+ ( ^plan n -- ) [: SQL-EXPRESSION ;] EACH+ ;

: ARGUMENT@ ( ^syntax n n -- n )
   {: state call:n index:n :}
   state call NODE-A@
   index 0 ?do state swap NODE-B@ loop state swap NODE-A@ ;

\ A variable is its term in the scope, SQL NULL where the scope does not
\ bind it.
: TERM+ ( ^plan n -- )
   {: plan node:n :}
   plan TREE node VARIABLE? 0= if
      plan plan PLAN-OUT @ node +TERM-ARG exit
   then
   plan plan PLAN-SCOPE @ plan node VAR LOOKUP {: b:^ :}
   b NULL-PTR = if plan s" NULL::jsonb" SQL+ exit then
   plan plan PLAN-OUT @ b +TERM ;

: IF+ ( ^plan n -- )
   {: plan call:n :} plan TREE {: state :}
   plan s" (CASE " SQL+ plan state call 0 ARGUMENT@ SQL-TEST
   plan s"  WHEN true THEN " SQL+
   plan state call 1 ARGUMENT@ SQL-EXPRESSION
   plan s"  WHEN false THEN " SQL+
   plan state call 2 ARGUMENT@ SQL-EXPRESSION
   plan s"  END)" SQL+ ;

: COALESCE+ ( ^plan n -- )
   {: plan call:n :}
   plan TREE call CALL-COUNT 0= if
      plan s" NULL::jsonb" SQL+ exit
   then
   plan s" coalesce(" SQL+
   plan plan TREE call NODE-A@ EXPRESSIONS+ plan s" )" SQL+ ;

: SHARE+ ( ^plan n -- )
   {: plan d:n :} plan PLAN-OUT @ plan PLAN-SHARE @ d + +INT ;

\ The plan's share of the byte limit and a comma: the first argument of
\ a function whose value can be longer than any one of its arguments.
: LIMIT+ ( ^plan -- )
   {: plan :} plan 0 SHARE+ plan s" ," SQL+ ;

: IRI-FUNCTION+ ( ^plan n -- )
   {: plan call:n :} plan TREE {: state :}
   plan s" sparql.iri(" SQL+ plan LIMIT+
   plan state call 0 ARGUMENT@ SQL-EXPRESSION plan s" ," SQL+
   state SYNTAX-DECLARED-BASE @ {: base:n :}
   base 0= if plan s" NULL::text" SQL+
   else plan state base WHOLE-IRI$ STRING+ then
   plan s" )" SQL+ ;

\ The aggregate call's record among the plan's aggregates.
: AGGREGATE-OF ( ^plan n -- ^aggregate )
   {: plan call:n :}
   plan PLAN-AGGREGATES @ plan call FIND-AGGREGATE VEC:AT ;

\ The shape of the aggregate call's value, GENERIC where it is none of
\ the plan's aggregates.
: AGGREGATE-SHAPE ( ^plan n -- n )
   {: plan call:n :}
   plan call FIND-AGGREGATE 0< if GENERIC exit then
   plan call AGGREGATE-OF AGGREGATE-NATIVE @ ;

\ The aggregate call's term: its SQL, `out` of it where it is a value.
: AGGREGATE+ ( ^plan n -- )
   {: plan call:n :}
   plan call AGGREGATE-OF {: a:^ :}
   a AGGREGATE-NATIVE @ {: k:n :} plan PLAN-OUT @ {: v:^ :}
   k 0< if v a AGGREGATE-SQL @ +SPLICE exit then
   v plan k SHAPE@ SHAPE-OUT @ a AGGREGATE-SQL @ +APPLY ;

: LOWER+ ( ^plan str -- )
   {: plan text:str :} plan PLAN-OUT @ {: out:^ :}
   text str> 0 ?do
      dup i + c@ STR:ASCII-LOWER out +BYTE c!
   loop drop ;

\ The names NAMED+ writes with LIMIT+ first; CONCAT+ and IRI-FUNCTION+
\ write their own.
: GROWS? ( ^syntax n -- bool )
   s" REPLACE UCASE LCASE ENCODE_FOR_URI" CALL-IN? ;

\ The built-in call as its SQL function's, its arguments written by q.
: NAMED-BY+ ( ^plan n [ ^plan n -- ] -- )
   {: plan call:n q :} plan TREE {: state :}
   plan s" sparql." SQL+ plan state call TEXT$ LOWER+
   plan s" (" SQL+
   state call GROWS? if plan LIMIT+ then
   plan state call NODE-A@ q EACH+
   plan s" )" SQL+ ;

: NAMED+ ( ^plan n -- ) [: SQL-EXPRESSION ;] NAMED-BY+ ;

\ The argument's place among CONCAT's terms, from 0, and whether it is
\ new: vars holds each term's variable, -1 for any other argument.
: CONCAT-PLACE ( ^plan ^VEC:vector<n> n -- n bool )
   {: plan vars:^ arg:n :}
   plan TREE arg VARIABLE? if plan arg VAR else -1 then {: id:n :}
   id -1 <> if
      vars VEC:COUNT 0 ?do
         vars i VEC:AT @ id = if i false unloop exit then
      loop
   then
   id vars VEC:PUSH ! vars VEC:COUNT 1- true ;

\ Writes CONCAT's terms by q, each variable once, and pushes each
\ argument's place among them.
: TERMS+ ( ^plan n ^VEC:vector<n> [ ^plan n -- ] -- )
   {: plan call:n places:^ q :} plan TREE {: state :}
   plan AL 0 [type] n VEC:NEW {: vars:^ :}
   state call NODE-A@ begin dup 0<> while
      {: list:n :} state list NODE-A@ {: arg:n :}
      plan vars arg CONCAT-PLACE {: k:n new:bool :}
      k places VEC:PUSH !
      new if
         k 0<> if plan s" ," SQL+ then
         plan arg q execute
      then
      state list NODE-B@
   repeat drop ;

\ The places, each from 1, comma separated.
: PLACES+ ( ^plan ^VEC:vector<n> -- )
   {: plan places:^ :}
   places VEC:COUNT 0 ?do
      i 0<> if plan s" ," SQL+ then
      plan PLAN-OUT @ places i VEC:AT @ 1+ +INT
   loop ;

\ CONCAT's call, its arguments written by q.
: CONCAT-BY+ ( ^plan n [ ^plan n -- ] -- )
   {: plan call:n q :}
   plan AL 0 [type] n VEC:NEW {: places:^ :}
   plan s" sparql.concat(" SQL+ plan LIMIT+
   plan s" ARRAY[" SQL+ plan call places q TERMS+
   plan s" ]::jsonb[],ARRAY[" SQL+ plan places PLACES+
   plan s" ]::int[])" SQL+ ;

: CONCAT+ ( ^plan n -- ) [: SQL-EXPRESSION ;] CONCAT-BY+ ;

\ Native text e's term by the generic calls alone, the arguments of its
\ STR, LCASE, UCASE and CONCAT calls written so too: each part once.
: GENERIC-TEXT+ ( ^plan n -- )
   {: plan e:n :} plan TREE {: state :}
   state e NODE-K N-CALL <> if plan e SQL-EXPRESSION exit then
   state e s" CONCAT" CALL-IS? if
      plan e [: RECURSE ;] CONCAT-BY+ exit
   then plan e [: RECURSE ;] NAMED-BY+ ;

\ An IRI's call: sparql.cast is NULL for an IRI that is no xsd
\ constructor, which takes one argument.
: CONSTRUCTOR+ ( ^plan n -- )
   {: plan call:n :} plan TREE {: state :}
   state call CALL-COUNT 1 <> if
      plan s" NULL::jsonb" SQL+ exit
   then
   plan s" sparql.cast(" SQL+ plan state call TEXT$ STRING+
   plan s" ," SQL+ plan state call 0 ARGUMENT@ SQL-EXPRESSION
   plan s" )" SQL+ ;

: INFIX-IS? ( ^plan n str -- bool )
   {: plan node:n text:str :}
   plan TREE node TEXT$ text STR:=CI ;

\ The binding of the call's one argument where it is native, else
\ NULL-PTR.
: NATIVE-ARGUMENT ( ^plan n -- ^binding )
   {: plan call:n :}
   plan TREE call CALL-COUNT 1 <> if NULL-PTR exit then
   plan plan TREE call 0 ARGUMENT@ NATIVE-VAR ;

: HOLDS@ ( ^plan ^binding -- holds )
   BINDING-SHAPE @ SHAPE@ SHAPE-HOLDS @ ;

: BOOL>SQL ( bool -- str ) if s" true" else s" false" then ;

\ Runs q, which appends an answer about b's term; where b may be
\ unbound, the answer is NULL there, as a function's of a NULL term is.
: ANSWER+ ( ^plan ^binding [ -- ] -- )
   {: plan b:^ q :}
   b BINDING-ALWAYS @ if q execute exit then
   plan s" (CASE WHEN " SQL+ plan PLAN-OUT @ b +BINDING
   plan s"  IS NOT NULL THEN " SQL+ q execute plan s"  END)" SQL+ ;

\ Appends SQL a as b's answer and answers true; false for an empty a.
: ANSWERED+ ( ^plan ^binding str -- bool )
   {: plan b:^ a:str :}
   a STR:LEN 0= if false exit then
   plan b [: plan a SQL+ ;] ANSWER+ true ;

\ Appends JSON term t as b's answer and answers true; false for an
\ empty t.
: TERM-ANSWERED+ ( ^plan ^binding str -- bool )
   {: plan b:^ t:str :}
   t STR:LEN 0= if false exit then
   plan b [: plan PLAN-OUT @ t +TERM-LITERAL ;] ANSWER+ true ;

\ Whether sparql.numeric reads none of the datatypes.
: NO-NUMBERS? ( ^VEC:vector<datatype> -- bool )
   {: list:^ :}
   list VEC:COUNT 0 ?do
      list i VEC:AT DATATYPE-IRI @ NUMERIC-TYPE? if false unloop exit then
   loop true ;

\ isNumeric's answer, SQL, of a value of shape k; empty where the
\ shape's holds settle none.
: NUMERIC-ANSWER$ ( ^plan n -- str )
   {: plan k:n :}
   plan k NUMBERS? if s" true" exit then
   plan k SHAPE@ SHAPE-HOLDS @ MATCH holds
      any OF s" " ENDOF
      uris OF s" false" ENDOF
      literals OF NO-NUMBERS? if s" false" else s" " then ENDOF
   ;MATCH ;

\ The kind test's answer, SQL, of a value of shape k; empty where the
\ shape's holds settle none.
: KIND-ANSWER$ ( ^plan n n -- str )
   {: plan call:n k:n :} plan TREE {: state :}
   state call s" ISNUMERIC" CALL-IS? if plan k NUMERIC-ANSWER$ exit then
   state call s" ISIRI ISURI" CALL-IN? {: iri:bool :}
   state call s" ISLITERAL" CALL-IS? {: literal:bool :}
   plan k SHAPE@ SHAPE-HOLDS @ MATCH holds
      any OF s" " ENDOF
      uris OF iri BOOL>SQL ENDOF
      literals OF drop literal BOOL>SQL ENDOF
   ;MATCH ;

\ Appends isIRI's, isURI's, isBlank's, isLiteral's or isNumeric's
\ answer where its native argument's holds settle it; whether it did.
: +KIND ( ^plan n -- bool )
   {: plan call:n :}
   plan TREE call s" ISIRI ISURI ISBLANK ISLITERAL ISNUMERIC" CALL-IN?
   0= if false exit then
   plan call NATIVE-ARGUMENT {: b:^ :}
   b NULL-PTR = if false exit then
   plan b plan call b BINDING-SHAPE @ KIND-ANSWER$ ANSWERED+ ;

\ The JSON term of IRI text iri, which holds no `"` or `\`.
: IRI-TERM$ ( ^plan str -- str )
   {: plan iri:str :} plan TREE {: state :}
   state s\" {\"type\":\"uri\",\"value\":\"" iri JOIN$ {: head:str :}
   state head s\" \"}" JOIN$ ;

\ DATATYPE's or LANG's term, JSON, of a literal of the datatypes; empty
\ where they settle none.
: LITERAL-TERM$ ( ^plan n ^VEC:vector<datatype> -- str )
   {: plan call:n list:^ :}
   plan TREE call s" LANG" CALL-IS? if
      list s" http://www.w3.org/1999/02/22-rdf-syntax-ns#langString"
      LISTED$? if s" " exit then
      s\" {\"type\":\"literal\",\"value\":\"\"}" exit
   then
   list VEC:COUNT 0= if s" " exit then
   list 0 VEC:AT DATATYPE-IRI @ {: d:str :}
   list d d ONLY$? if plan d IRI-TERM$ else s" " then ;

\ Whether DATATYPE of a literal of the datatypes is its term's own: of
\ several, none a string's, so each term states its datatype.
: OWN-DATATYPE? ( ^plan n ^VEC:vector<datatype> -- bool )
   {: plan call:n list:^ :}
   plan TREE call s" DATATYPE" CALL-IS? 0= if false exit then
   list VEC:COUNT 2 < if false exit then
   list s" http://www.w3.org/2001/XMLSchema#string" LISTED$?
   if false exit then
   list s" http://www.w3.org/1999/02/22-rdf-syntax-ns#langString"
   LISTED$? 0= ;

\ Appends the IRI term of b's term's datatype.
: +OWN-DATATYPE ( ^plan ^binding -- )
   {: plan b:^ :}
   plan s" jsonb_build_object('type','uri','value',(" SQL+
   plan plan PLAN-OUT @ b +TERM plan s" )->>'datatype')" SQL+ ;

\ Appends DATATYPE's or LANG's term where its native argument's holds
\ settle it; whether it did.
: +KIND-TERM ( ^plan n -- bool )
   {: plan call:n :}
   plan TREE call s" DATATYPE LANG" CALL-IN? 0= if false exit then
   plan call NATIVE-ARGUMENT {: b:^ :}
   b NULL-PTR = if false exit then
   plan b HOLDS@ MATCH holds
      any OF false ENDOF
      uris OF plan s" NULL::jsonb" SQL+ true ENDOF
      literals OF {: list:^ :}
         plan call list OWN-DATATYPE? if
            plan b [: plan b +OWN-DATATYPE ;] ANSWER+ true
         else plan b plan call list LITERAL-TERM$ TERM-ANSWERED+ then
      ENDOF
   ;MATCH ;

: DATATYPE-CALL? ( ^syntax n -- bool )
   {: state e:n :}
   state e NODE-K N-CALL <> if false exit then
   state e s" DATATYPE" CALL-IS? ;

\ The comparison's DATATYPE operand and IRI operand, either way round;
\ 0 0 where it has none.
: DATATYPE-PAIR ( ^plan n -- n n )
   {: plan node:n :} plan TREE {: state :}
   state node NODE-A@ {: a:n :}  state node NODE-B@ {: b:n :}
   state a DATATYPE-CALL? state b NODE-K N-IRI = and if a b exit then
   state b DATATYPE-CALL? state a NODE-K N-IRI = and if b a exit then
   0 0 ;

\ DATATYPE = c's answer, SQL, of a literal of the datatypes, `!=`'s
\ where negated; empty where they settle none.
: DATATYPE-EQUAL$ ( ^VEC:vector<datatype> str bool -- str )
   {: list:^ c:str negated:bool :}
   list c LISTED$? 0= if negated BOOL>SQL exit then
   list c c ONLY$? if negated 0= BOOL>SQL else s" " then ;

\ Appends DATATYPE = or != an IRI where the native argument's holds
\ settle it; whether it did.
: +DATATYPE-EQUAL ( ^plan n -- bool )
   {: plan node:n :}
   plan node DATATYPE-PAIR {: call:n c:n :}
   call 0= if false exit then
   plan call NATIVE-ARGUMENT {: b:^ :}
   b NULL-PTR = if false exit then
   plan TREE c WHOLE-IRI$ {: iri:str :}
   plan node s" !=" INFIX-IS? {: negated:bool :}
   plan b HOLDS@ MATCH holds
      any OF false ENDOF
      uris OF plan s" NULL::boolean" SQL+ true ENDOF
      literals OF {: list:^ :}
         plan b list iri negated DATATYPE-EQUAL$ ANSWERED+
      ENDOF
   ;MATCH ;

\ The binding of the call's one native argument where it is always bound,
\ else NULL-PTR.
: SURE-ARGUMENT ( ^plan n -- ^binding )
   {: plan call:n :}
   plan call NATIVE-ARGUMENT {: b:^ :}
   b NULL-PTR = if b exit then
   b BINDING-ALWAYS @ if b else NULL-PTR then ;

\ Test t's answer, SQL, where it is a kind test or DATATYPE = or != an
\ IRI that its always bound native argument's holds settle; else empty.
: STATIC-TEST$ ( ^plan n -- str )
   {: plan t:n :} plan TREE {: state :}
   state t NODE-K N-CALL = if
      state t s" ISIRI ISURI ISBLANK ISLITERAL ISNUMERIC" CALL-IN?
      0= if s" " exit then
      plan t SURE-ARGUMENT {: b:^ :}
      b NULL-PTR = if s" " exit then
      plan t b BINDING-SHAPE @ KIND-ANSWER$ exit
   then
   state t NODE-K N-BINARY <> if s" " exit then
   plan t s" =" INFIX-IS? plan t s" !=" INFIX-IS? or
   0= if s" " exit then
   plan t DATATYPE-PAIR {: call:n c:n :}
   call 0= if s" " exit then
   plan call SURE-ARGUMENT {: b:^ :}
   b NULL-PTR = if s" " exit then
   plan b HOLDS@ MATCH holds
      any OF s" " ENDOF
      uris OF s" " ENDOF
      literals OF {: list:^ :}
         list state c WHOLE-IRI$ plan t s" !=" INFIX-IS? DATATYPE-EQUAL$
      ENDOF
   ;MATCH ;

\ The branch, 1 or 2, that an IF's STATIC-TEST$ chooses, else 0.
: STATIC-CHOICE ( ^plan n -- n )
   {: plan e:n :} plan TREE {: state :}
   state e NODE-K N-CALL <> if 0 exit then
   state e s" IF" CALL-IS? 0= if 0 exit then
   plan state e 0 ARGUMENT@ STATIC-TEST$ {: a:str :}
   a s" true" STR:= if 1 exit then
   a s" false" STR:= if 2 else 0 then ;

\ Appends the branch STATIC-CHOICE chooses of the call; whether it did.
: +CHOSEN ( ^plan n -- bool )
   {: plan call:n :}
   plan call STATIC-CHOICE {: k:n :}
   k 0= if false exit then
   plan plan TREE call k ARGUMENT@ SQL-EXPRESSION true ;

: CALL-TERM+ ( ^plan n -- )
   {: plan call:n :} plan TREE {: state :}
   plan call +KIND-TERM if exit then
   plan call +CHOSEN if exit then
   state call TEXT$ BUILTIN? 0= if plan call CONSTRUCTOR+ exit then
   state call s" IF" CALL-IS? if plan call IF+ exit then
   state call s" COALESCE" CALL-IS? if plan call COALESCE+ exit then
   state call s" IRI URI" CALL-IN? if
      plan call IRI-FUNCTION+ exit
   then
   state call AGGREGATE? if plan call AGGREGATE+ exit then
   state call s" CONCAT" CALL-IS? if plan call CONCAT+ exit then
   plan call NAMED+ ;

\ `(c0 IS NOT NULL OR c1 IS NOT NULL ...)` of the spread's columns.
: ANY-PART+ ( ^plan ^spread -- )
   {: plan sp:^ :}
   plan s" (" SQL+
   sp PART-COUNT 0 ?do
      i 0<> if plan s"  OR " SQL+ then
      plan PLAN-OUT @ sp i PART-AT sp SPREAD-ALIAS @ +PART-UNDER
      plan s"  IS NOT NULL" SQL+
   loop plan s" )" SQL+ ;

\ Tests b's columns IS NOT NULL, never a slot's `present` column: that is
\ NULL in a row an OPTIONAL leaves out.
: +IS-BOUND ( ^plan ^binding -- )
   {: plan b:^ :}
   b BINDING-SPREAD @ {: sp:^ :}
   sp NULL-PTR <> if plan sp ANY-PART+ exit then
   plan s" (" SQL+ plan PLAN-OUT @ b +BINDING
   plan s"  IS NOT NULL)" SQL+ ;

: BOUND+ ( ^plan n -- )
   {: plan call:n :}
   plan plan TREE call 0 ARGUMENT@ VAR {: var:n :}
   plan plan PLAN-SCOPE @ var LOOKUP {: b:^ :}
   b NULL-PTR = if plan s" false" SQL+ exit then
   plan b +IS-BOUND ;

\ Where e is STR of a natively bound variable whose shape holds IRIs
\ alone or literals alone, its binding; else NULL-PTR. A blank node's
\ STR is an error, so a shape that may hold one stays generic.
: STR-VAR ( ^plan n -- ^binding )
   {: plan e:n :} plan TREE {: state :}
   state e NODE-K N-CALL <> if NULL-PTR exit then
   state e s" STR" CALL-IS? 0= if NULL-PTR exit then
   plan e NATIVE-ARGUMENT {: b:^ :}
   b NULL-PTR = if b exit then
   plan b HOLDS@ MATCH holds
      any OF NULL-PTR ENDOF
      uris OF b ENDOF
      literals OF drop b ENDOF
   ;MATCH ;

\ Whether e is LCASE, UCASE or CONCAT.
: TEXT-CALL? ( ^syntax n -- bool )
   {: state e:n :}
   state e NODE-K N-CALL <> if false exit then
   state e s" LCASE UCASE CONCAT" CALL-IN? ;

\ Whether e is native text: a string operand that compares natively, a
\ STR-VAR, or LCASE, UCASE or CONCAT of native texts. Each argument of
\ such a call is tested, and the call's answer recorded for TEXT-TERM+.
: TEXT? ( ^plan n -- bool )
   {: plan e:n :} plan TREE {: state :}
   state e TEXT-CALL? if
      true state e NODE-A@ begin dup 0<> while
         {: all:bool list:n :}
         plan state list NODE-A@ recurse all and  state list NODE-B@
      repeat drop {: text:bool :}
      text if 1 else 0 then plan PLAN-TEXT-CALLS @ e + c!
      text exit
   then
   plan e STR-VAR NULL-PTR <> if true exit then
   state e NODE-K N-CALL = if false exit then
   plan e OPERAND-CLASS TEXTUAL = ;

\ Whether native text e is written whole: no LCASE, UCASE or CONCAT.
: LEAF? ( ^plan n -- bool )
   {: plan e:n :} plan TREE e TEXT-CALL? 0= ;

\ The store's first root shape q answers true for, else GENERIC.
: ROOT-OF ( ^plan [ ^plan n -- bool ] -- n )
   {: plan q :}
   plan PLAN-STORE @ STORE-SHAPES @ VEC:COUNT 0 ?do
      plan i ROOT i = if
         plan i q execute if i unloop exit then
      then
   loop GENERIC ;

: STRING-ROOT ( ^plan -- n ) [: STRINGS? ;] ROOT-OF ;

\ STR of b's value, an IRI's text or a literal's lexical form: a text
\ column itself, else its term's `value`.
: STR-LEAF+ ( ^plan ^binding -- )
   {: plan b:^ :}
   plan b BINDING-SHAPE @ STRINGS? if plan PLAN-OUT @ b +BINDING exit then
   plan s" ((" SQL+ plan plan PLAN-OUT @ b +TERM
   plan s" )->>'value')" SQL+ ;

\ Native text e that is LEAF?: a literal's string, STR-VAR's text, else
\ its variable's value.
: LEAF+ ( ^plan n -- )
   {: plan e:n :}
   plan TREE e NODE-K N-LITERAL = if
      plan plan TREE e TEXT$ STRING+ exit
   then
   plan e STR-VAR {: s:^ :}
   s NULL-PTR <> if plan s STR-LEAF+ exit then
   plan PLAN-OUT @ plan e VALUE-OF +BINDING ;

: LEAF-BYTES+ ( ^plan n -- )
   {: plan e:n :}
   plan TREE e NODE-K N-LITERAL = if
      plan PLAN-OUT @ plan TREE e TEXT$ STR:LEN +INT exit
   then
   plan s" octet_length(" SQL+ plan e LEAF+ plan s" )" SQL+ ;

\ An upper bound of native text e's bytes, an LCASE's or UCASE's cut to
\ one past the share so no depth overflows a bigint.
: MAX-BYTES+ ( ^plan n -- )
   {: plan e:n :} plan TREE {: state :}
   plan e LEAF? if plan e LEAF-BYTES+ exit then
   state e s" CONCAT" CALL-IS? if
      plan s" (0::bigint" SQL+
      state e NODE-A@ begin dup 0<> while
         {: list:n :} plan s" +" SQL+
         plan state list NODE-A@ recurse  state list NODE-B@
      repeat drop plan s" )" SQL+ exit
   then
   plan s" least(3::bigint*" SQL+ plan state e 0 ARGUMENT@ recurse
   plan s" ," SQL+ plan 1 SHARE+ plan s" )" SQL+ ;

\ Native text e built with no bound.
: PLAIN+ ( ^plan n -- )
   {: plan e:n :} plan TREE {: state :}
   plan e LEAF? if plan e LEAF+ exit then
   state e s" CONCAT" CALL-IS? if
      plan s" (''" SQL+
      state e NODE-A@ begin dup 0<> while
         {: list:n :} plan s" ||" SQL+
         plan state list NODE-A@ recurse  state list NODE-B@
      repeat drop plan s" )" SQL+ exit
   then
   state e s" LCASE" CALL-IS?
   if plan s" lower(" SQL+ else plan s" upper(" SQL+ then
   plan state e 0 ARGUMENT@ recurse
   plan s\"  COLLATE \"pg_unicode_fast\")" SQL+ ;

\ Native text e as SQL text.
: TEXT+ ( ^plan n -- )
   {: plan e:n :}
   plan e LEAF? if plan e LEAF+ exit then
   plan s" (CASE WHEN " SQL+ plan e MAX-BYTES+
   plan s" <=" SQL+ plan 0 SHARE+ plan s"  THEN " SQL+ plan e PLAIN+
   plan s"  ELSE (" SQL+ plan e GENERIC-TEXT+
   plan s" )->>'value' END)" SQL+ ;

\ Whether the call is CONTAINS, STRSTARTS or STRENDS of native texts.
: TEXT-TEST? ( ^plan n -- bool )
   {: plan call:n :} plan TREE {: state :}
   state call s" CONTAINS STRSTARTS STRENDS" CALL-IN? 0= if false exit then
   plan state call 0 ARGUMENT@ TEXT?
   plan state call 1 ARGUMENT@ TEXT? and ;

\ text as a LIKE pattern, `\`, `%` and `_` escaped, `%` before unless it
\ starts and after unless it ends; in the syntax arena, as the plan keeps it.
: PATTERN$ ( ^plan str bool bool -- str )
   {: plan text:str starts:bool ends:bool :}
   plan TREE SYNTAX-ARENA @ ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: out:^ :}
   out text STR:LEN 2 * 2 + VEC:RESERVE
   starts 0= if [char] % out VEC:PUSH c! then
   text STR:LEN 0 ?do
      text STR:DATA i + c@ {: b:n :}
      b [char] \ = b [char] % = or b [char] _ = or
      if [char] \ out VEC:PUSH c! then
      b out VEC:PUSH c!
   loop
   ends 0= if [char] % out VEC:PUSH c! then
   out VEC:BYTES ;

\ `'%'||` text b with LIKE's `\`, `%` and `_` escaped.
: SUFFIX+ ( ^plan n -- )
   {: plan b:n :}
   plan s" '%'||replace(replace(replace(" SQL+ plan b TEXT+
   plan s" ,E'\\',E'\\\\'),'%',E'\\%'),'_',E'\\_')" SQL+ ;

\ Native text e as LIKE's left side.
: LIKE-OPERAND+ ( ^plan n -- )
   {: plan e:n :} plan TREE {: state :}
   plan e LEAF? if
      plan e LEAF+ plan s\"  COLLATE \"pg_unicode_fast\"" SQL+ exit
   then
   state e s" LCASE UCASE" CALL-IN? if
      plan state e 0 ARGUMENT@ LEAF? if plan e PLAIN+ exit then
   then
   plan e TEXT+ ;

\ The test with a literal second argument as a LIKE pattern.
: LITERAL-LIKE+ ( ^plan n -- )
   {: plan call:n :} plan TREE {: state :}
   state call s" STRSTARTS" CALL-IS? {: starts:bool :}
   state call s" STRENDS" CALL-IS? {: ends:bool :}
   plan s" (" SQL+ plan state call 0 ARGUMENT@ LIKE-OPERAND+
   plan s"  LIKE " SQL+
   state state call 1 ARGUMENT@ TEXT$ {: text:str :}
   plan plan text starts ends PATTERN$ STRING+ plan s" )" SQL+ ;

: POSITION+ ( ^plan n n bool -- )
   {: plan a:n b:n starts:bool :}
   starts if plan s" starts_with(" SQL+ else plan s" (strpos(" SQL+ then
   plan a TEXT+ plan s" ," SQL+ plan b TEXT+
   starts if plan s" )" SQL+ else plan s" )>0)" SQL+ then ;

: TEXT-TEST+ ( ^plan n -- )
   {: plan call:n :} plan TREE {: state :}
   state call 0 ARGUMENT@ {: a:n :}  state call 1 ARGUMENT@ {: b:n :}
   state b NODE-K N-LITERAL = if plan call LITERAL-LIKE+ exit then
   state call s" STRENDS" CALL-IS? if
      plan s" (" SQL+ plan a TEXT+ plan s"  LIKE " SQL+
      plan b SUFFIX+ plan s" )" SQL+ exit
   then
   plan a b state call s" STRSTARTS" CALL-IS? POSITION+ ;

\ Whether e is native text written whole but no literal: a text column
\ or STR-VAR.
: VAR-TEXT? ( ^plan n -- bool )
   {: plan e:n :}
   plan TREE e NODE-K N-LITERAL = if false exit then
   plan e TEXT? plan e LEAF? and ;

\ Whether it is REGEX of a VAR-TEXT? and literals, the pattern ASCII.
: REGEX-TEST? ( ^plan n -- bool )
   {: plan call:n :} plan TREE {: state :}
   state call s" REGEX" CALL-IS? 0= if false exit then
   plan state call 0 ARGUMENT@ VAR-TEXT? 0= if false exit then
   state call 1 ARGUMENT@ {: p:n :}
   plan p LITERAL-CLASS TEXTUAL <> if false exit then
   state call CALL-COUNT 3 = if
      plan state call 2 ARGUMENT@ LITERAL-CLASS TEXTUAL <> if false exit then
   then
   state p TEXT$ {: text:str :}
   text STR:LEN 0 ?do
      text STR:DATA i + c@ $7F > if false unloop exit then
   loop true ;

\ `~` of the text and the operand of the pattern and flags, '' if none.
: REGEX-TEST+ ( ^plan n -- )
   {: plan call:n :} plan TREE {: state :}
   plan s" (" SQL+ plan state call 0 ARGUMENT@ LEAF+
   plan s\"  COLLATE \"pg_unicode_fast\" ~ sparql.regex_operand(" SQL+
   plan state state call 1 ARGUMENT@ TEXT$ STRING+ plan s" ," SQL+
   state call CALL-COUNT 3 = if state state call 2 ARGUMENT@ TEXT$
   else s" " then {: flags:str :}
   plan flags STRING+ plan s" ))" SQL+ ;

\ Appends coalesce's `,false)`, `,true)` where negated.
: MISSED+ ( ^plan bool -- )
   {: plan negated:bool :}
   plan s" ," SQL+ plan negated BOOL>SQL SQL+ plan s" )" SQL+ ;

\ Appends `coalesce(k = in(c),false)`, `<>` and `true` where negated, of
\ a and b, a native IRI binding k and an IRI c; whether they are.
: +IRI-EQUAL ( ^plan n n bool -- bool )
   {: plan a:n b:n negated:bool :}
   plan a b IRI-PAIR {: k:^ c:n :}
   k NULL-PTR = if false exit then
   negated if s"  <> " else s"  = " then {: op:str :}
   plan k [:
      plan s" coalesce(" SQL+ plan PLAN-OUT @ k +BINDING plan op SQL+
      plan plan PLAN-OUT @ 0 k c +NATIVE plan negated MISSED+
   ;] ANSWER+ true ;

\ Appends sameTerm of an IRI-PAIR as +IRI-EQUAL does; whether it did.
: +SAME-TERM ( ^plan n -- bool )
   {: plan call:n :} plan TREE {: state :}
   state call s" SAMETERM" CALL-IS? 0= if false exit then
   plan state call 0 ARGUMENT@ state call 1 ARGUMENT@ false +IRI-EQUAL ;

: CALL-TEST+ ( ^plan n -- )
   {: plan call:n :} plan TREE {: state :}
   state call EXISTS-CALL? if plan call EXISTS+ exit then
   state call s" BOUND" CALL-IS? if plan call BOUND+ exit then
   plan call +KIND if exit then
   plan call TEXT-TEST? if plan call TEXT-TEST+ exit then
   plan call REGEX-TEST? if plan call REGEX-TEST+ exit then
   plan call +SAME-TERM if exit then
   plan call NAMED+ ;

: LOGICAL+ ( ^plan n -- )
   {: plan node:n :} plan TREE {: state :}
   plan s" (" SQL+ plan state node NODE-A@ SQL-TEST
   plan node s" &&" INFIX-IS? if plan s"  AND " SQL+
   else plan s"  OR " SQL+ then
   plan state node NODE-B@ SQL-TEST plan s" )" SQL+ ;

\ Appends `(NOT ` when the operator is the negative one.
: NEGATED+ ( ^plan n str -- bool )
   {: plan node:n negative:str :}
   plan node negative INFIX-IS?
   dup if plan s" (NOT " SQL+ then ;

: NATIVE+ ( ^plan n ^binding n -- )
   {: plan c:n k:^ e:n :} plan plan PLAN-OUT @ c k e +NATIVE ;

\ Appends `x <= e AND x <> o`, `>=` for op `>` or `>=`, of the edges of
\ `x op d`, x a number and d a float or double literal.
: EDGE+ ( ^plan ^binding n n str -- )
   {: plan k:^ x:n d:n op:str :}
   plan NUMERIC k x NATIVE+
   op s" <" STR:STARTS-WITH? if s"  <= " else s"  >= " then {: test:str :}
   plan test SQL+ plan plan PLAN-OUT @ s" sparql.promoted_edge" d op +EDGE-CALL
   plan s"  AND " SQL+ plan NUMERIC k x NATIVE+ plan s"  <> " SQL+
   plan plan PLAN-OUT @ s" sparql.promoted_open" d op +EDGE-CALL ;

\ Appends `(x op d)` for op = <> < <= > or >=, x a number and d a float or
\ double literal, x promoted to d's type as SPARQL does.
: PROMOTED+ ( ^plan ^binding n n str -- )
   {: plan k:^ x:n d:n op:str :}
   op s" <>" STR:= if
      plan s" (NOT " SQL+ plan k x d s" =" RECURSE plan s" )" SQL+ exit
   then
   plan s" (" SQL+
   op s" =" STR:= if
      plan k x d s" >=" EDGE+ plan s"  AND " SQL+ plan k x d s" <=" EDGE+
   else plan k x d op EDGE+ then
   plan s" )" SQL+ ;

\ Appends `(a = m)` of operands a and m in class c, by PROMOTED+ where one
\ is a float or double literal.
: IN-MEMBER+ ( ^plan n ^binding n n -- )
   {: plan c:n k:^ a:n m:n :}
   plan m FLOATING? if plan k a m s" =" PROMOTED+ exit then
   plan a FLOATING? if plan k m a s" =" PROMOTED+ exit then
   plan s" (" SQL+ plan c k a NATIVE+ plan s"  = " SQL+
   plan c k m NATIVE+ plan s" )" SQL+ ;

\ `(a = m1 OR ...)`, under NOT for NOT IN, of `a IN (list)` in class c.
: IN-MEMBERS+ ( ^plan n n ^binding -- )
   {: plan node:n c:n k:^ :} plan TREE {: state :}
   plan node s" NOT IN" NEGATED+ {: negated:bool :}
   state node NODE-A@ {: a:n :}
   state node NODE-B@ {: list:n :}
   plan s" (" SQL+
   list begin dup 0<> while
      {: each:n :}
      each list <> if plan s"  OR " SQL+ then
      plan c k a state each NODE-A@ IN-MEMBER+
      state each NODE-B@
   repeat drop plan s" )" SQL+
   negated if plan s" )" SQL+ then ;

\ `(a IN (list))` or NOT IN of the node's native operands in class c;
\ IN-MEMBERS+ where one is a float or double literal.
: NATIVE-IN+ ( ^plan n n -- )
   {: plan node:n c:n :} plan TREE {: state :}
   plan node IN-NATIVE {: k:^ :}
   plan state node NODE-A@ FLOATING? plan node FLOATING-MEMBER? or if
      plan node c k IN-MEMBERS+ exit
   then
   plan s" (" SQL+ plan c k state node NODE-A@ NATIVE+
   plan node s" NOT IN" INFIX-IS? if plan s"  NOT" SQL+ then
   plan s"  IN (" SQL+
   state node NODE-B@ {: list:n :}
   list begin dup 0<> while
      {: each:n :}
      each list <> if plan s" ," SQL+ then
      plan c k state each NODE-A@ NATIVE+
      state each NODE-B@
   repeat drop plan s" ))" SQL+ ;

\ Appends `coalesce((k IN (in(c1),...)),false)`, NOT IN and `true` where
\ negated, of `a IN (list)` with a native IRI binding k; whether it did.
: +IRI-IN ( ^plan n -- bool )
   {: plan node:n :}
   plan node IRI-IN-VAR {: k:^ :}
   k NULL-PTR = if false exit then
   plan node s" NOT IN" INFIX-IS? {: negated:bool :}
   plan k [:
      plan s" coalesce(" SQL+ plan node 0 NATIVE-IN+ plan negated MISSED+
   ;] ANSWER+ true ;

\ `(a IN (list))` or `(a NOT IN (list))` of terms where IRI-LIST?: as
\ sparql.in, as an IRI equals a term only where it is that term; whether
\ it wrote it.
: +TERM-IN ( ^plan n -- bool )
   {: plan node:n :} plan TREE {: state :}
   state node IRI-LIST? 0= if false exit then
   plan s" (" SQL+ plan state node NODE-A@ SQL-EXPRESSION
   plan node s" NOT IN" INFIX-IS?
   if plan s"  NOT IN (" SQL+ else plan s"  IN (" SQL+ then
   plan state node NODE-B@ EXPRESSIONS+ plan s" ))" SQL+ true ;

: IN+ ( ^plan n -- )
   {: plan node:n :} plan TREE {: state :}
   plan node IN-CLASS {: c:n :}
   c 0<> if plan node c NATIVE-IN+ exit then
   plan node KEYED-NOT-IN {: k:^ :}
   k NULL-PTR <> if
      plan plan PLAN-OUT @ k state node NODE-B@ +KEYED-NOT-IN exit
   then
   plan node +IRI-IN if exit then
   plan node +TERM-IN if exit then
   plan node s" NOT IN" NEGATED+ {: negated:bool :}
   plan s" sparql.in(" SQL+
   plan state node NODE-A@ SQL-EXPRESSION
   plan s" ,ARRAY[" SQL+
   plan state node NODE-B@ EXPRESSIONS+
   plan s" ]::jsonb[])" SQL+
   negated if plan s" )" SQL+ then ;

\ The operator's two terms and the call's `)`.
: OPERANDS+ ( ^plan n -- )
   {: plan node:n :} plan TREE {: state :}
   plan state node NODE-A@ SQL-EXPRESSION plan s" ," SQL+
   plan state node NODE-B@ SQL-EXPRESSION plan s" )" SQL+ ;

\ Whether e is a computed native value, no variable.
: COMPUTED? ( ^plan n -- bool )
   {: plan e:n :}
   plan TREE e VARIABLE? if false exit then plan e NATIVE-VALUE? ;

\ `(a op b)` of the node's native operands in class c; PROMOTED+ where one
\ is a float or double literal. Ordered strings compare COLLATE "C", b's
\ too where computed: an LCASE's or UCASE's is "pg_unicode_fast", which
\ an explicit "C" on a alone conflicts with.
: NATIVE-PAIR+ ( ^plan n n str bool -- )
   {: plan node:n c:n op:str ordered:bool :} plan TREE {: state :}
   plan node PAIR-NATIVE {: k:^ :}
   state node NODE-A@ {: a:n :} state node NODE-B@ {: b:n :}
   plan b FLOATING? if plan k a b op PROMOTED+ exit then
   plan a FLOATING? if plan k b a op MIRRORED PROMOTED+ exit then
   ordered c TEXTUAL = and {: text:bool :}
   plan s" (" SQL+ plan c k a NATIVE+
   text if plan s\"  COLLATE \"C\"" SQL+ then
   plan s"  " SQL+ plan op SQL+ plan s"  " SQL+ plan c k b NATIVE+
   text plan b COMPUTED? and if plan s\"  COLLATE \"C\"" SQL+ then
   plan s" )" SQL+ ;

\ `(a = b)` or `(a <> b)` of terms where either is an IRI: as
\ sparql.equal, as an IRI equals a term only where it is that term;
\ whether it wrote it.
: +TERM-EQUAL ( ^plan n -- bool )
   {: plan node:n :} plan TREE {: state :}
   state node NODE-A@ {: a:n :} state node NODE-B@ {: b:n :}
   state a NODE-K N-IRI <> state b NODE-K N-IRI <> and
   if false exit then
   plan s" (" SQL+ plan a SQL-EXPRESSION
   plan node s" !=" INFIX-IS?
   if plan s"  <> " SQL+ else plan s"  = " SQL+ then
   plan b SQL-EXPRESSION plan s" )" SQL+ true ;

: EQUAL+ ( ^plan n -- )
   {: plan node:n :} plan TREE {: state :}
   plan node +DATATYPE-EQUAL if exit then
   plan node PAIR-CLASS {: c:n :}
   c 0<> if
      plan node s" !=" INFIX-IS? if s" <>" else s" =" then {: op:str :}
      plan node c op false NATIVE-PAIR+ exit
   then
   plan node KEYED-UNEQUAL {: k:^ x:n :}
   k NULL-PTR <> if plan plan PLAN-OUT @ k x +KEYED-UNEQUAL exit then
   plan state node NODE-A@ state node NODE-B@
   plan node s" !=" INFIX-IS? +IRI-EQUAL if exit then
   plan node +TERM-EQUAL if exit then
   plan node s" !=" NEGATED+ {: negated:bool :}
   plan s" sparql.equal(" SQL+ plan node OPERANDS+
   negated if plan s" )" SQL+ then ;

: ORDERED+ ( ^plan n -- )
   {: plan node:n :}
   plan node PAIR-CLASS {: c:n :}
   c 0<> if
      plan node c plan TREE node TEXT$ true NATIVE-PAIR+ exit
   then
   plan s" sparql.relation('" SQL+
   plan node s" <" INFIX-IS? if plan s" <" SQL+ then
   plan node s" <=" INFIX-IS? if plan s" <=" SQL+ then
   plan node s" >" INFIX-IS? if plan s" >" SQL+ then
   plan node s" >=" INFIX-IS? if plan s" >=" SQL+ then
   plan s" '," SQL+ plan node OPERANDS+ ;

: EITHER? ( ^plan n str str -- bool )
   {: plan node:n a:str b:str :}
   plan node a INFIX-IS? plan node b INFIX-IS? or ;

: ARITHMETIC? ( ^plan n -- bool )
   {: plan node:n :}
   plan node s" +" s" -" EITHER? plan node s" *" s" /" EITHER? or ;

: BINARY-TEST+ ( ^plan n -- )
   {: plan node:n :}
   plan node s" &&" s" ||" EITHER? if plan node LOGICAL+ exit then
   plan node s" IN" s" NOT IN" EITHER? if plan node IN+ exit then
   plan node s" =" s" !=" EITHER? if plan node EQUAL+ exit then
   plan node ORDERED+ ;

: BINARY-TERM+ ( ^plan n -- )
   {: plan node:n :}
   plan s" sparql.arithmetic(" SQL+
   plan plan TREE node TEXT$ STRING+ plan s" ," SQL+
   plan node OPERANDS+ ;

: NOT+ ( ^plan n -- )
   {: plan node:n :}
   plan s" (NOT " SQL+ plan plan TREE node NODE-A@ SQL-TEST
   plan s" )" SQL+ ;

: SIGN+ ( ^plan n -- )
   {: plan node:n :}
   plan s" sparql.arithmetic(" SQL+
   plan node s" +" INFIX-IS? if plan s" 'u+'," SQL+ else plan s" 'u-'," SQL+ then
   plan s" NULL::jsonb," SQL+
   plan plan TREE node NODE-A@ SQL-EXPRESSION plan s" )" SQL+ ;

: COMPARISON? ( ^plan n -- bool )
   {: plan e:n :}
   plan e s" =" s" !=" EITHER? plan e s" <" s" <=" EITHER? or
   plan e s" >" s" >=" EITHER? or ;

\ Whether e is a call or operator SQL NULL wherever an argument is: IN and
\ NOT IN only on the left and with a list, as sparql.in of none is false.
: USE? ( ^plan n -- bool )
   {: plan e:n :} plan TREE {: state :}
   state e NODE-K {: k:n :}
   k N-CALL = if
      state e s" ISIRI ISURI ISBLANK ISLITERAL ISNUMERIC DATATYPE LANG"
      CALL-IN?
      state e s" STR SAMETERM CONTAINS STRSTARTS STRENDS LCASE UCASE CONCAT"
      CALL-IN? or exit
   then
   k N-BINARY <> if false exit then
   plan e s" IN" s" NOT IN" EITHER? if state e NODE-B@ 0<> exit then
   plan e COMPARISON? ;

\ Whether a spread splits at USE? node e: only these writers read a variable
\ operand natively, STR only into a STRING-ROOT; any other writes the same
\ text with a column or its term.
: SPLIT-AT? ( ^plan n -- bool )
   {: plan e:n :} plan TREE {: state :}
   plan e USE? 0= if false exit then
   state e NODE-K N-CALL <> if true exit then
   state e s" ISIRI ISURI ISBLANK ISLITERAL ISNUMERIC DATATYPE LANG" CALL-IN?
   state e s" CONTAINS STRSTARTS STRENDS SAMETERM" CALL-IN? or
   state e s" STR" CALL-IS? plan STRING-ROOT 0< 0= and or ;

\ Whether e is SQL NULL wherever variable var is unbound: var, or a USE?
\ node of such an argument.
: NULLS? ( ^plan n n -- bool )
   {: plan e:n var:n :} plan TREE {: state :}
   state e VARIABLE? if plan e VAR var = exit then
   plan e USE? 0= if false exit then
   state e NODE-K N-BINARY = if
      plan state e NODE-A@ var RECURSE if true exit then
      plan e s" IN" s" NOT IN" EITHER? if false exit then
      plan state e NODE-B@ var RECURSE exit
   then
   state e NODE-A@ begin dup 0<> while
      {: list:n :}
      plan state list NODE-A@ var RECURSE if true exit then
      state list NODE-B@
   repeat drop false ;

\ Variable node e's number where the scope binds it with a spread, else
\ -1.
: SPREAD-NUMBER ( ^plan n -- n )
   {: plan e:n :} plan e VAR {: k:n :}
   plan plan PLAN-SCOPE @ k LOOKUP {: b:^ :}
   b NULL-PTR = if -1 exit then
   b BINDING-SPREAD @ NULL-PTR = if -1 else k then ;

\ v, the variable found so far (-1 none, -2 several), after finding w (-1 none).
: ONE-OF ( n n -- n )
   {: v:n w:n :}
   w 0< v w = or if v exit then
   v -1 = if w else -2 then ;

\ The variable with a spread that e reads, v the one found so far: -1
\ for none, -2 for several or where e holds EXISTS or an aggregate.
: SPREAD-VAR ( ^plan n n -- n )
   {: plan e:n v:n :} plan TREE {: state :}
   e 0= v -2 = or if v exit then
   state e VARIABLE? if v plan e SPREAD-NUMBER ONE-OF exit then
   state e NODE-K {: k:n :}
   k N-CALL = if
      state e EXISTS-CALL? state e AGGREGATE? or if -2 exit then
   then
   k N-CALL = k N-UNARY = or k N-BINARY = or k N-LIST = or
   0= if v exit then
   plan state e NODE-A@ v RECURSE {: a:n :}
   plan state e NODE-B@ a RECURSE {: b:n :}
   plan state e NODE-C@ b RECURSE ;

\ For SPLIT-AT? node e, NULL wherever the one variable with a spread it
\ reads is unbound, that variable's binding; else NULL-PTR.
: SPREAD-OF ( ^plan n -- ^binding )
   {: plan e:n :}
   plan e SPLIT-AT? 0= if NULL-PTR exit then
   plan e -1 SPREAD-VAR {: v:n :}
   v 0< if NULL-PTR exit then
   plan e v NULLS? 0= if NULL-PTR exit then
   plan plan PLAN-SCOPE @ v LOOKUP ;

\ Copies to list the scope's binding of each variable but var that e
\ reads, once each.
: +READ-BINDINGS ( ^plan n n ^VEC:vector<binding> -- )
   {: plan e:n var:n list:^ :} plan TREE {: state :}
   e 0= if exit then
   state e VARIABLE? if
      plan e VAR {: k:n :}
      k var = list k FIND-VAR -1 > or if exit then
      plan plan PLAN-SCOPE @ k LOOKUP {: o:^ :}
      o NULL-PTR <> if o list COPY-BINDING then exit
   then
   state e NODE-K {: kind:n :}
   kind N-CALL = kind N-UNARY = or kind N-BINARY = or kind N-LIST = or
   0= if exit then
   plan state e NODE-A@ var list RECURSE
   plan state e NODE-B@ var list RECURSE
   plan state e NODE-C@ var list RECURSE ;

\ A layer under no scope, in the work arena, of copies of the bindings of
\ e's variables, b's last for ARM+: over the scope LOOKUP may answer b.
: ARM-LAYER ( ^plan n ^binding -- ^layer )
   {: plan e:n b:^ :}
   plan WORK-AL 2 BINDINGS-IN {: bs:^ :}
   plan e b BINDING-VAR @ bs +READ-BINDINGS b bs COPY-BINDING
   plan WORK-AL [type] layer ALLOC:NEW {: l:^ :}
   bs l LAYER-BINDINGS ! NULL-PTR l LAYER-UNDER ! l ;

\ e written by q in scope l, l's last binding set, always bound, to shape and sql.
: ARM+ ( ^plan n [ ^plan n -- ] ^layer n ^rel -- )
   {: plan e:n q l:^ shape:n sql:^ :}
   l LAYER-BINDINGS @ LAST {: c:^ :}
   c c BINDING-VAR @ shape sql s" " SET-BINDING
   plan PLAN-SCOPE @ {: scope:^ :}
   l plan PLAN-SCOPE ! plan e q execute scope plan PLAN-SCOPE ! ;

\ ARM+'s text, in a new rel.
: ARM-SQL ( ^plan n [ ^plan n -- ] ^layer n ^rel -- ^rel )
   {: plan e:n q l:^ shape:n sql:^ :}
   plan PLAN-OUT @ {: out:^ :} plan NEW-SQL {: v:^ :}
   v plan PLAN-OUT ! plan e q l shape sql ARM+ out plan PLAN-OUT ! v ;

\ Whether e, written by q, reads column k of the spread natively.
: NATIVE? ( ^plan n [ ^plan n -- ] ^layer ^spread n -- bool )
   {: plan e:n q l:^ sp:^ k:n :}
   plan sp k SPREAD-PART {: shape:n v:^ :}
   plan e q l shape v ARM-SQL {: a:^ :}
   plan sp [: k = ;] TERM-COLUMNS {: t:^ :}
   plan PLAN-CURSORS @ a plan e q l GENERIC t ARM-SQL REL= 0= ;

\ Stores NATIVE? of column k at flag; the work arena drops the trial
\ texts, not the parameters they add.
: MARK-NATIVE ( ^plan n [ ^plan n -- ] ^layer ^spread n ^bool -- )
   {: plan e:n q l:^ sp:^ k:n flag:^ :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan plan WORK-AL NEW-TRANSIENT
   [: plan e q l sp k NATIVE? flag ! ;] IN-TEXTS work mark ARENA:CUT ;

: ANY-SET? ( ^VEC:vector<bool> -- bool )
   {: flags:^ :}
   flags VEC:COUNT 0 ?do
      flags i VEC:AT @ if true unloop exit then
   loop false ;

\ `(CASE WHEN c IS NOT NULL THEN e ... ELSE e END)`: an arm per column whose
\ flag is set, the ELSE over the other columns' terms where any is left.
: CASE+ ( ^plan n [ ^plan n -- ] ^layer ^spread ^VEC:vector<bool> -- )
   {: plan e:n q l:^ sp:^ natives:^ :}
   plan s" (CASE" SQL+
   sp PART-COUNT 0 ?do
      natives i VEC:AT @ if
         plan sp i SPREAD-PART {: shape:n v:^ :}
         plan s"  WHEN " SQL+ plan PLAN-OUT @ v +SPLICE
         plan s"  IS NOT NULL THEN " SQL+ plan e q l shape v ARM+
      then
   loop
   plan sp [: natives swap VEC:AT @ 0= ;] TERM-COLUMNS {: rest:^ :}
   rest EMPTY? 0= if
      plan s"  ELSE " SQL+ plan e q l GENERIC rest ARM+
   then plan s"  END)" SQL+ ;

\ CASE+ over the columns of b's spread that e, written by q, reads
\ natively; e as q writes it where it reads none natively.
: SPREAD+ ( ^plan n ^binding [ ^plan n -- ] -- )
   {: plan e:n b:^ q :}
   b BINDING-SPREAD @ {: sp:^ :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan e b ARM-LAYER {: l:^ :}
   plan WORK-AL sp PART-COUNT [type] bool VEC:NEW {: natives:^ :}
   sp PART-COUNT 0 ?do plan e q l sp i natives i VEC:AT MARK-NATIVE loop
   natives ANY-SET? if plan e q l sp natives CASE+ else plan e q execute then
   work mark ARENA:CUT ;

: BOOLEAN-CALL? ( ^plan n -- bool )
   {: plan call:n :}
   plan TREE call EXISTS-CALL? if true exit then
   plan TREE call
      s" BOUND CONTAINS STRSTARTS STRENDS LANGMATCHES REGEX ISIRI ISURI ISBLANK ISLITERAL ISNUMERIC SAMETERM"
      CALL-IN? ;

: BOOLEAN? ( ^plan n -- bool )
   {: plan node:n :}
   plan TREE node NODE-K case
      N-UNARY of plan node s" !" INFIX-IS? exit endof
      N-BINARY of plan node ARITHMETIC? 0= exit endof
      N-CALL of plan node BOOLEAN-CALL? exit endof
   endcase false ;

: BOOLEAN-FORM+ ( ^plan n -- )
   {: plan node:n :}
   plan TREE node NODE-K case
      N-UNARY of plan node NOT+ endof
      N-BINARY of plan node BINARY-TEST+ endof
      plan node CALL-TEST+
   endcase ;

\ The boolean-valued expression as an SQL boolean.
: BOOLEAN+ ( ^plan n -- )
   {: plan node:n :}
   plan node SPREAD-OF {: b:^ :}
   b NULL-PTR <> if plan node b [: BOOLEAN-FORM+ ;] SPREAD+ exit then
   plan node BOOLEAN-FORM+ ;

\ The expression's effective boolean value; a native boolean binding's is
\ its column.
: TEST+ ( ^plan n -- )
   {: plan node:n :}
   plan node BOOLEAN? if plan node BOOLEAN+ exit then
   plan node BOOLEAN-VAR {: b:^ :}
   b NULL-PTR <> if plan PLAN-OUT @ b +BINDING exit then
   plan s" sparql.ebv(" SQL+ plan node SQL-EXPRESSION
   plan s" )" SQL+ ;

: TERM-FORM+ ( ^plan n -- )
   {: plan node:n :}
   plan TREE node NODE-K case
      N-UNARY of plan node SIGN+ endof
      N-BINARY of plan node BINARY-TERM+ endof
      N-CALL of plan node CALL-TERM+ endof
      \ N-VAR, N-IRI or N-LITERAL: the parser makes no other expression.
      plan node TERM+
   endcase ;

\ e's term as SQL-EXPRESSION writes it, e a text call last walked, in
\ this scope, by its parent's TEXT? or GENERIC-TERM+'s VALUE-SHAPE: a
\ native text's value's term, else the generic call of its arguments so
\ written. Writing a sibling walks only the sibling's subtree, so e's
\ record holds and a generic nest is walked once.
: TEXT-TERM+ ( ^plan n -- )
   {: plan e:n :} plan TREE {: state :}
   state e TEXT-CALL? 0= if plan e SQL-EXPRESSION exit then
   plan PLAN-TEXT-CALLS @ e + c@ 0<> {: text:bool :}
   text plan STRING-ROOT 0< 0= and if
      plan plan PLAN-OUT @ plan e VALUE-OF +TERM exit
   then
   state e s" CONCAT" CALL-IS? if plan e [: RECURSE ;] CONCAT-BY+ exit then
   plan e [: RECURSE ;] NAMED-BY+ ;

\ The expression's term by the generic calls, VALUE-SHAPE having just
\ found it GENERIC; a boolean's is sparql.boolean of its test.
: GENERIC-TERM+ ( ^plan n -- )
   {: plan node:n :}
   plan node BOOLEAN? if
      plan s" sparql.boolean(" SQL+ plan node BOOLEAN+
      plan s" )" SQL+ exit
   then
   plan TREE node TEXT-CALL? if plan node TEXT-TERM+ exit then
   plan node TERM-FORM+ ;

: NUMBER-ROOT ( ^plan -- n ) [: NUMBERS? ;] ROOT-OF ;

\ Integer literal e's value where it is 0 to 2147483647, an int4, else -1.
: INT-LITERAL ( ^plan n -- n )
   {: plan e:n :}
   plan TREE e NODE-K N-LITERAL <> if -1 exit then
   plan e NODE-KNOWN KNOWN-TERM-DATATYPE @
   s" http://www.w3.org/2001/XMLSchema#integer" STR:= 0= if -1 exit then
   plan TREE e TEXT$ STR:>NUMBER? MATCH option
      none OF -1 ENDOF
      some OF ENDOF
   ;MATCH {: k:n :}
   k 0< k 2147483647 > or if -1 else k then ;

\ SUBSTR's shape where its string is a native one and its start, at
\ least 1, and length are INT-LITERALs: the string's root; else GENERIC.
: SUBSTR-SHAPE ( ^plan n -- n )
   {: plan e:n :} plan TREE {: state :}
   state e CALL-COUNT {: count:n :}
   plan state e 1 ARGUMENT@ INT-LITERAL 1 < if GENERIC exit then
   count 3 = if
      plan state e 2 ARGUMENT@ INT-LITERAL 0< if GENERIC exit then
   then
   plan state e 0 ARGUMENT@ VALUE-SHAPE {: x:n :}
   x 0< if GENERIC exit then
   plan x STRINGS? if plan x ROOT else GENERIC then ;

\ Whether e is xsd:integer of one argument.
: INTEGER-CAST? ( ^syntax n -- bool )
   {: state e:n :}
   state e TEXT$ s" http://www.w3.org/2001/XMLSchema#integer" STR:=
   state e CALL-COUNT 1 = and ;

\ xsd:integer's shape where its argument is a native string or number:
\ the NUMBER-ROOT; else GENERIC.
: INTEGER-SHAPE ( ^plan n -- n )
   {: plan e:n :}
   plan plan TREE e 0 ARGUMENT@ VALUE-SHAPE {: x:n :}
   x 0< if GENERIC exit then
   plan x STRINGS? plan x NUMBERS? or 0= if GENERIC exit then
   plan NUMBER-ROOT ;

\ The arguments an IF or a COALESCE chooses from, as a ?do range: an
\ IF's branches, every one of a COALESCE's.
: CHOICES ( ^plan n -- n n )
   {: plan e:n :}
   plan TREE e s" IF" CALL-IS? if 3 1 exit then
   plan TREE e CALL-COUNT 0 ;

\ The spread of variable a's binding in the scope, else NULL-PTR.
: ARG-SPREAD ( ^plan n -- ^spread )
   {: plan a:n :}
   plan TREE a VARIABLE? 0= if NULL-PTR exit then
   plan plan PLAN-SCOPE @ plan a VAR LOOKUP {: b:^ :}
   b NULL-PTR = if NULL-PTR exit then
   b BINDING-SPREAD @ ;

\ Folds shape x into forms, by root the form of the shapes so far.
: +FORM ( ^plan ^VEC:vector<n> n -- )
   {: plan forms:^ x:n :}
   forms plan x ROOT VEC:AT {: at:^ :}
   at @ 0< if x else plan at @ x UNITED then at ! ;

\ Folds the shapes of choice a's parts into forms; false where a is no
\ native value or variable spread over native parts.
: +ARG-FORMS ( ^plan ^VEC:vector<n> n -- bool )
   {: plan forms:^ a:n :}
   plan a ARG-SPREAD {: sp:^ :}
   sp NULL-PTR <> if
      sp TERM-PART? if false exit then
      sp PART-COUNT 0 ?do
         plan forms sp i PART-AT SPREAD-PART-SHAPE @ +FORM
      loop true exit
   then
   plan a VALUE-SHAPE {: x:n :}
   x 0< if false exit then
   plan forms x +FORM true ;

\ By root, of al, the form of the parts of e's choices there, -1 where
\ none has one; NULL-PTR where a choice is not native, e reads two
\ spread variables or e is volatile, so one CASE tests it once.
: CHOICE-FORMS ( ^plan ^ALLOC:allocator n -- ^VEC:vector<n> )
   {: plan al:^ e:n :}
   plan TREE e VOLATILE? if NULL-PTR exit then
   plan e -1 SPREAD-VAR -2 = if NULL-PTR exit then
   plan PLAN-STORE @ STORE-SHAPES @ VEC:COUNT {: count:n :}
   al count [type] n VEC:NEW {: forms:^ :}
   count 0 ?do -1 forms i VEC:AT ! loop
   plan e CHOICES ?do
      plan forms plan TREE e i ARGUMENT@ +ARG-FORMS
      0= if NULL-PTR unloop exit then
   loop forms ;

\ How many roots forms has a form in, and its last.
: FORMED ( ^VEC:vector<n> -- n n )
   {: forms:^ :}
   0 GENERIC forms VEC:COUNT 0 ?do
      forms i VEC:AT @ {: x:n :}
      x 0< 0= if drop 1+ x then
   loop ;

\ VALUE-SHAPE of an IF or a COALESCE: the chosen branch's where an IF's
\ test is static, else its choices' one form; GENERIC where they have
\ forms in several roots or none.
: SELECT-SHAPE ( ^plan n -- n )
   {: plan e:n :}
   plan e STATIC-CHOICE {: k:n :}
   k 0<> if plan plan TREE e k ARGUMENT@ VALUE-SHAPE exit then
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan plan WORK-AL e CHOICE-FORMS {: forms:^ :}
   forms NULL-PTR = if GENERIC else
      forms FORMED swap 1 = 0= if drop GENERIC then
   then work mark ARENA:CUT ;

\ VALUE-SHAPE: a variable's binding's shape, a constant's KNOWN; an
\ aggregate's AGGREGATE-SHAPE; an IF's or a COALESCE's SELECT-SHAPE;
\ SUBSTR's or xsd:integer's; the STRING-ROOT for a call that is native
\ text; else GENERIC.
: EXPRESSION-SHAPE ( ^plan n -- n )
   {: plan e:n :} plan TREE {: state :}
   state e VARIABLE? if
      plan plan PLAN-SCOPE @ plan e VAR LOOKUP {: b:^ :}
      b NULL-PTR = if GENERIC exit then
      b BINDING-SHAPE @ exit
   then
   state e CONSTANT? if KNOWN exit then
   state e NODE-K N-CALL <> if GENERIC exit then
   state e AGGREGATE? if plan e AGGREGATE-SHAPE exit then
   state e s" IF COALESCE" CALL-IN? if plan e SELECT-SHAPE exit then
   state e s" SUBSTR" CALL-IS? if plan e SUBSTR-SHAPE exit then
   state e INTEGER-CAST? if plan e INTEGER-SHAPE exit then
   plan e TEXT? if plan STRING-ROOT else GENERIC then ;

\ SUBSTR of a native string, the string written once.
: SUBSTR+ ( ^plan n -- )
   {: plan e:n :} plan TREE {: state :}
   plan PLAN-OUT @ {: v:^ :}
   plan s" substring(" SQL+
   v plan state e 0 ARGUMENT@ VALUE-OF +BINDING
   plan s"  FROM " SQL+ v plan state e 1 ARGUMENT@ INT-LITERAL +INT
   state e CALL-COUNT 3 = if
      plan s"  FOR " SQL+ v plan state e 2 ARGUMENT@ INT-LITERAL +INT
   then plan s" )" SQL+ ;

\ xsd:integer of a native number, `trunc`; of a native string,
\ sparql.text_integer.
: INTEGER+ ( ^plan n -- )
   {: plan e:n :}
   plan plan TREE e 0 ARGUMENT@ VALUE-OF {: b:^ :}
   plan PLAN-OUT @ {: v:^ :}
   plan b BINDING-SHAPE @ NUMBERS? if v s" trunc" b +CALL-OF exit then
   v s" sparql.text_integer" b +CALL-OF ;

\ VALUE-OF each of e's choices, of al.
: CHOICE-VALUES ( ^plan n -- ^VEC:vector<binding> )
   {: plan e:n :}
   plan e CHOICES {: limit:n start:n :}
   plan AL limit start - [type] binding VEC:NEW {: bs:^ :}
   limit start ?do
      bs i start - VEC:AT plan plan TREE e i ARGUMENT@ VALUE-OF TAKE
   loop bs ;

\ Appends b's value in root r: its own where it is of r, its spread's
\ parts of r, else NULL.
: +ROOT-VALUE ( ^plan ^binding n -- )
   {: plan b:^ r:n :}
   b BINDING-SPREAD @ {: sp:^ :}
   sp NULL-PTR <> if
      plan r sp ROOT-COLUMNS {: v:^ :}
      v EMPTY? if plan s" NULL" SQL+ exit then
      plan PLAN-OUT @ v +SPLICE exit
   then
   plan b BINDING-SHAPE @ ROOT r =
   if plan PLAN-OUT @ b +BINDING else plan s" NULL" SQL+ then ;

\ Appends IF e's value in root r, bs its branches' values.
: +IF-ROOT ( ^plan n ^VEC:vector<binding> n -- )
   {: plan e:n bs:^ r:n :}
   plan s" (CASE " SQL+ plan plan TREE e 0 ARGUMENT@ SQL-TEST
   plan s"  WHEN true THEN " SQL+ plan bs 0 VEC:AT r +ROOT-VALUE
   plan s"  WHEN false THEN " SQL+ plan bs 1 VEC:AT r +ROOT-VALUE
   plan s"  END)" SQL+ ;

\ Appends COALESCE's value in r, the root of each of bs, its arguments'
\ values.
: +COALESCE-ROOT ( ^plan ^VEC:vector<binding> n -- )
   {: plan bs:^ r:n :}
   plan s" coalesce(" SQL+
   bs VEC:COUNT 0 ?do
      i 0<> if plan s" ," SQL+ then plan bs i VEC:AT r +ROOT-VALUE
   loop plan s" )" SQL+ ;

\ Appends COALESCE's value in root r, bs its arguments' values: the
\ first bound one's there.
: +FIRST-BOUND ( ^plan ^VEC:vector<binding> n -- )
   {: plan bs:^ r:n :}
   plan s" (CASE" SQL+
   bs VEC:COUNT 0 ?do
      plan s"  WHEN " SQL+ plan bs i VEC:AT +IS-BOUND
      plan s"  THEN " SQL+ plan bs i VEC:AT r +ROOT-VALUE
   loop plan s"  END)" SQL+ ;

\ e's value in root r, a new rel, bs its choices' values; one: r is the
\ root of every choice.
: ROOT-SQL ( ^plan n ^VEC:vector<binding> n bool -- ^rel )
   {: plan e:n bs:^ r:n one:bool :}
   plan PLAN-OUT @ {: out:^ :} plan NEW-SQL {: v:^ :}
   v plan PLAN-OUT !
   plan TREE e s" IF" CALL-IS? if plan e bs r +IF-ROOT
   else one if plan bs r +COALESCE-ROOT
   else plan bs r +FIRST-BOUND then then
   out plan PLAN-OUT ! v ;

\ The spread of e's value, a part per root forms has a form in, bs its
\ choices' values.
: SELECT-SPREAD ( ^plan n ^VEC:vector<binding> ^VEC:vector<n>
      -- ^spread )
   {: plan e:n bs:^ forms:^ :}
   plan AL forms FORMED drop [type] spread-part VEC:NEW {: ps:^ :}
   0 forms VEC:COUNT 0 ?do
      forms i VEC:AT @ {: x:n :}
      x 0< 0= if
         ps over VEC:AT {: p:^ :}
         x p SPREAD-PART-SHAPE ! s" " p SPREAD-PART-TEXT !
         plan e bs i false ROOT-SQL p SPREAD-PART-SQL ! 1+
      then
   loop drop
   plan AL [type] spread ALLOC:NEW {: sp:^ :}
   s" " sp SPREAD-ALIAS ! ps sp SPREAD-PARTS ! sp ;

\ VALUE-OF an IF or a COALESCE: its chosen branch's where an IF's test is
\ static; its one form's value; GENERIC with SELECT-SPREAD where its
\ choices have forms in several roots; else NULL-PTR.
: SELECT-VALUE ( ^plan n -- ^binding )
   {: plan e:n :}
   plan e STATIC-CHOICE {: k:n :}
   k 0<> if plan plan TREE e k ARGUMENT@ VALUE-OF exit then
   plan plan AL e CHOICE-FORMS {: forms:^ :}
   forms NULL-PTR = if NULL-PTR exit then
   forms FORMED {: count:n x:n :}
   count 0= if NULL-PTR exit then
   plan e CHOICE-VALUES {: bs:^ :}
   plan AL [type] binding ALLOC:NEW {: b:^ :}
   count 1 = if
      b -1 x plan e bs plan x ROOT true ROOT-SQL s" " SET-BINDING
   else
      plan e bs forms SELECT-SPREAD {: sp:^ :}
      plan sp [: drop true ;] TERM-COLUMNS {: term:^ :}
      b -1 GENERIC term s" " SET-BINDING sp b BINDING-SPREAD !
   then false b BINDING-ALWAYS ! b ;

\ Whether VALUE-OF e has a spread: a variable's binding with one, an
\ IF's chosen branch's, or SELECT-VALUE's of several roots.
: EXPRESSION-SPREAD? ( ^plan n -- bool )
   {: plan e:n :} plan TREE {: state :}
   state e VARIABLE? if plan e ARG-SPREAD NULL-PTR <> exit then
   state e NODE-K N-CALL <> if false exit then
   state e s" IF COALESCE" CALL-IN? 0= if false exit then
   plan e STATIC-CHOICE {: k:n :}
   k 0<> if plan state e k ARGUMENT@ recurse exit then
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan plan WORK-AL e CHOICE-FORMS {: forms:^ :}
   forms NULL-PTR = if false else forms FORMED drop 1 > then
   work mark ARENA:CUT ;

\ The SQL of e's computed value of shape k: a native aggregate's column,
\ a native SUBSTR's SUBSTR+, an xsd:integer's INTEGER+, a native text's
\ TEXT+, a GENERIC one's term.
: VALUE-SQL+ ( ^plan n n -- )
   {: plan e:n k:n :} plan TREE {: state :}
   k 0< if plan e GENERIC-TERM+ exit then
   state e AGGREGATE? if
      plan PLAN-OUT @ plan e AGGREGATE-OF AGGREGATE-SQL @ +SPLICE exit
   then
   state e s" SUBSTR" CALL-IS? if plan e SUBSTR+ exit then
   state e INTEGER-CAST? if plan e INTEGER+ exit then
   plan e TEXT+ ;

\ VALUE-OF: a variable's binding, a constant's CONSTANT-VALUE, an IF's or a
\ COALESCE's SELECT-VALUE, else a new one of VALUE-SHAPE, its SQL
\ VALUE-SQL+'s, which may be NULL.
: COMPUTE-VALUE ( ^plan n -- ^binding )
   {: plan e:n :} plan TREE {: state :}
   state e VARIABLE? if
      plan plan PLAN-SCOPE @ plan e VAR LOOKUP {: b:^ :}
      b NULL-PTR <> if b exit then
   then
   state e CONSTANT? if plan e CONSTANT-VALUE exit then
   state e NODE-K N-CALL = if
      state e s" IF COALESCE" CALL-IN? if
         plan e SELECT-VALUE {: s:^ :}
         s NULL-PTR <> if s exit then
      then
   then
   plan e VALUE-SHAPE {: k:n :}
   plan PLAN-OUT @ {: out:^ :} plan NEW-SQL {: v:^ :}
   v plan PLAN-OUT ! plan e k VALUE-SQL+ out plan PLAN-OUT !
   plan AL [type] binding ALLOC:NEW {: b:^ :}
   b -1 k v s" " SET-BINDING false b BINDING-ALWAYS ! b ;

\ The term of the expression's value; a GENERIC or KNOWN one is written
\ in place, as VALUE-OF would hold it.
: VALUE+ ( ^plan n -- )
   {: plan node:n :}
   plan node VALUE-SHAPE 0< if plan node GENERIC-TERM+ exit then
   plan plan PLAN-OUT @ plan node VALUE-OF +TERM ;

: EXPRESSION+ ( ^plan n -- )
   {: plan node:n :}
   plan node BOOLEAN? 0= if
      plan node SPREAD-OF {: b:^ :}
      b NULL-PTR <> if plan node b [: VALUE+ ;] SPREAD+ exit then
   then plan node VALUE+ ;

: INSTALL-FORMS ( -- )
   ['] EXPRESSION+ is SQL-EXPRESSION ['] TEST+ is SQL-TEST
   ['] EXPRESSION-SHAPE is VALUE-SHAPE ['] COMPUTE-VALUE is VALUE-OF
   ['] EXPRESSION-SPREAD? is VALUE-SPREAD? ;

INSTALL-FORMS

;package
