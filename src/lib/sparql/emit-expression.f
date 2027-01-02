\ Expression errors are SQL NULL in value and test forms.
\ FILTER and HAVING consume effective boolean values.
\ CASE and COALESCE keep SPARQL's selected terms and short-circuiting.
\ A left run of three or more arithmetic operators is one call: PostgreSQL's
\ parser bounds how deep calls nest, and from three on one call is shorter.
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
\ Where the column's binding has `fragments` f and the literal a byte above
\ 0x7F, that LIKE, and LCASE's or UCASE's `=` with such a literal, is CASE
\ WHEN f(l,true) IS NULL THEN it ELSE (f(x,false) @> f(l,true) AND it
\ without its upper(lower(...)) half) END.
\ REGEX of a text column or such a STR with literal pattern and flags,
\ the pattern ASCII, is `~` of it COLLATE "pg_unicode_fast" and
\ sparql.regex_operand of them, which the planner computes once and a
\ trigram index on it serves; under LC_CTYPE C such an index misses rows
\ for a non-ASCII cased letter, so any other REGEX is the generic call.
\ LCASE and UCASE are sparql.lcase and sparql.ucase, CONCAT `||`, each
\ NULL where an argument is. An argument holding them is built so only
\ where its size is within the share of the byte limit, so no text its build
\ or its generic call makes passes it; else it is the generic call's, which
\ fails with SQLSTATE 54000 where one does. One holding a volatile call is
\ the generic call's alone, drawn once for each row, unless constants,
\ booleans and IFs bound it as below. The size is a column's or STR's
\ bytes, a literal's, three times an LCASE's or UCASE's argument's, the sum
\ of CONCAT's arguments', and the bound of a part they bound within the
\ share, NULL or not. Another NULL text's is NULL, which takes the generic
\ call, and 0 in an IF's, COALESCE's or STR's size, as is an operand's no
\ solution binds: else an IF's size, 0 where its test is NULL, would drop a
\ NULL branch's other texts, and a COALESCE that passes an arm would take the
\ generic call. A text that calls EXISTS is sized from its parts, so only a
\ variable that copies an EXISTS runs it in a size: a choice's size is the
\ greatest of its choices', a settled IF's its branch's, SUBSTR's its
\ argument's and STR's its argument's, or for a choice of other values the
\ greatest of its choices' STRs', for an xsd:integer its argument's STR's.
\ An IF, COALESCE or STR that holds an LCASE, UCASE or CONCAT inside another
\ is written in its size, its build and its generic call, so the outermost
\ call's one size serves every text in it: any other IF's is its branch's, 0
\ where its test is NULL, and any other COALESCE's the sum of all its arms',
\ since an arm it passes has joined every operand before its unbound one.
\ That computes arms the COALESCE never takes, so one bounds each arm by its
\ own where an arm's size calls REGEX, holds a text with a bound of its own,
\ or reads a variable that is not one stored column, which may copy a REGEX
\ or an EXISTS; so does an IF whose test holds a call whose value can outgrow
\ its arguments or whose branch has a bound of its own.
\ An LCASE or UCASE of a column, STR, literal or choice that LIKE reads, or
\ that `=` or `!=` compares with a constant, has no bound of its own: it enters
\ no answer, is at most three times its argument, and a per-row error would bar
\ the index. Each part is written at most three times however deep the calls
\ and such choices nest. A leaf holding a call whose value can outgrow its
\ arguments, as in an IF's test or branch, SUBSTR, STR of a choice of strings
\ and other values, a COALESCE that bounds each arm or an EXISTS's group, is
\ instead written once, as a column of a sub-SELECT whose OFFSET 0 keeps
\ PostgreSQL from copying it into the reads. Where constants, booleans and
\ IFs bound a text within the share, it is built with no bound; else a
\ nested one that may hold a volatile call is the generic call alone: a
\ sub-SELECT runs one that reads no column once for all rows. One that may
\ hold an EXISTS, no such call in its arguments holding another, is written
\ three times: a sub-SELECT runs for each row an EXISTS PostgreSQL hashes
\ once outside it.
\ Native texts carry no language tag, so the two are compatible; a tagged
\ argument stays generic.
\
\ An expression's form is decided in a scope from its operands' forms, and
\ its writers take each operand's form from its parent's. An `&&` or `||`
\ holds an arm's form only where the arm holds an `&&` or `||`; any other
\ arm's form is cut once its spread is read and decided again, in the same
\ scope, when the arm is written. A run of them at a condition's root has
\ no forms of its own.
\ An expression's value is a binding: a variable's own, a constant's, or
\ a computed one. STR of a value whose shape holds IRIs alone or literals
\ alone, or of one bound to several columns, and LCASE, UCASE or CONCAT
\ of native texts are values of the store's first root shape holding
\ strings, written as their native text; their term is that shape's
\ `out` of it, and a comparison, a text test, an ORDER BY or a binding
\ reads them as a column of it. A boolean-valued expression is a value of
\ the first root shape holding booleans. Any other computed value, and
\ one of a store with no such root, is GENERIC, its term the generic
\ call's; a text test reads native text with or without that root. Where
\ the store has it, STR of a variable bound to several columns is split
\ as below.
\ SUBSTR of a native string whose start, at least 1, and length are
\ integer literals of an int4 is `substring` of it in its root. xsd:integer
\ of a native number is its `trunc`, of a native string the integer its
\ text spells as sparql.cast reads it, trimmed and within sparql.numeric's
\ 16,383 bytes, else NULL: each a value of the store's first root shape
\ holding numbers.
\ IF and COALESCE choose among their choices' values, IF's branches or
\ COALESCE's arguments, where they are not volatile and, unless they are a
\ value of one root, read no second variable bound to several columns, EXISTS
\ or aggregate, which each root's column would write again. A choice no
\ solution binds is left out; a constant is its value in the root whose
\ `in` keeps its term: a string's, a canonical xsd:integer's or a
\ boolean's. In one root they are a value of it, IF's CASE of its
\ branches or COALESCE's coalesce; in several, or where a choice is a
\ known term no root holds, a GENERIC value with a column per root and a
\ term column last, each the CASE of the choices' values there, NULL in a
\ choice with none, COALESCE's testing each choice bound, IF's linking its
\ test, written once. A reader of one root, such as a join, reads that
\ root's column alone; a reader that makes one value of it, its term, STR,
\ BOUND or ORDER BY key, reads the choices' values themselves: IF's one
\ CASE of its test, written once; COALESCE's term their coalesce, its
\ BOUND the OR of theirs, its STR the coalesce of theirs where no shape
\ holds a blank node, its key and any other STR one CASE testing each bound.
\ A GENERIC choice, a spread with a term column, or a known term a root
\ holds that is no constant kept as above makes it one generic CASE. An IF
\ whose test the holds below settle where its variable is always bound is
\ its branch; a volatile IF or COALESCE is one generic CASE.
\
\ isIRI, isURI, isBlank, isLiteral, isNumeric, DATATYPE, LANG, and
\ DATATYPE = or != an IRI, of a natively bound variable are answered from
\ its shape's `holds` where that settles them, NULL where it is unbound;
\ DATATYPE of literals of several datatypes, none a string's, is built
\ from its term's `datatype`. `=`, `!=`, IN and NOT IN of a term and IRIs
\ are JSONB's own: an IRI equals a term only where it is that term;
\ `=` and `!=` of native IRIs of shapes that hold no one term, and
\ sameTerm of any such shapes, are answered while compiling.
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
\ every term. A test a condition's root reaches through `&&` and `||` alone
\ is instead the OR of the CASE's arms, each guarded as the CASE guards it,
\ since PostgreSQL estimates an OR's arms and not a CASE. BOUND of the
\ variable tests the columns.

require src/lib/sparql/store.f
require src/lib/sparql/emit-plan.f
require src/lib/sparql/emit-parameter.f
require src/lib/sparql/emit-binding.f
require src/lib/sparql/emit-triple.f
require src/lib/sparql/emit-filter.f
require src/lib/sparql/emit-alias.f
require src/lib/sparql/emit-union.f
require src/lib/sparql/emit-fold.f
require src/lib/sparql/statement.f
require src/lib/sparql/region.f
require src/lib/sparql/write.f
require src/lib/sparql/syntax.f
require src/lib/sparql/parse.f
require src/lib/sparql/lex.f
require src/lib/sparql/iri.f
require src/lib/sparql/terms.f
require src/lib/vector.f
require src/lib/sparql/expression.f
require src/lib/sparql/validate.f
require src/lib/sparql/segs.f

package SPARQL
private

\ An expression's test, written by its form, FORM-OF's.
defer TEST-OF+ ( ^plan n ^form -- )
\ The SQL of VALUE-AT's value; a computed one written only here makes no rel.
defer VALUE-OF+ ( ^plan n ^form -- )

: EACH+ ( ^plan n ^form n [ ^plan n ^form -- ] -- )
   {: plan expressions:n f:^ at:n q :} plan TREE {: state :}
   at expressions begin dup 0<> while
      {: i:n list:n :}
      plan state list NODE-A@ f i ARG-FORM q execute
      state list NODE-B@ {: next:n :}
      next 0<> if plan s" ," SQL+ then
      i 1+ next
   repeat 2drop ;

: EXPRESSIONS+ ( ^plan n ^form n -- ) [: TERM-OF+ ;] EACH+ ;

\ A variable is its term in the scope, SQL NULL where the scope does not
\ bind it.
: TERM+ ( ^plan n -- )
   {: plan node:n :}
   plan TREE node VARIABLE? 0= if
      plan plan PLAN-OUT @ node +TERM-ARG exit
   then
   plan plan PLAN-SCOPE @ plan node VAR LOOKUP MATCH nullable
      none OF plan s" NULL::jsonb" SQL+ ENDOF
      some OF {: b:^ :} plan plan PLAN-OUT @ b +TERM ENDOF
   ;MATCH ;

: IF-BY+ ( ^plan n ^form [ ^plan n ^form -- ] -- )
   {: plan call:n f:^ q :} plan TREE {: state :}
   plan s" (CASE " SQL+ plan state call 0 ARGUMENT@ f 0 ARG-FORM TEST-OF+
   plan s"  WHEN true THEN " SQL+
   plan state call 1 ARGUMENT@ f 1 ARG-FORM q execute
   plan s"  WHEN false THEN " SQL+
   plan state call 2 ARGUMENT@ f 2 ARG-FORM q execute
   plan s"  END)" SQL+ ;

\ SPARQL's COALESCE skips an argument that errors, and a COALESCE errors
\ exactly where all of its arguments do, so one that is not volatile
\ gives its arguments in its place in a COALESCE.
: SPLICED? ( ^syntax n -- bool )
   {: state e:n :}
   state e NODE-K N-CALL <> if false exit then
   state e OP-COALESCE OP? state e VOLATILE? 0= and ;

\ The COALESCE call's argument count, each SPLICED? one's in its place.
: SPLICED-COUNT ( ^syntax n -- n )
   {: state call:n :}
   0 state call NODE-A@ begin dup 0<> while
      {: list:n :} state list NODE-A@ {: arg:n :}
      state arg SPLICED? if state arg RECURSE + else 1+ then
      state list NODE-B@
   repeat drop ;

\ IF's branches, from 1, or COALESCE's arguments, from 0: limit, start.
: CHOICES ( ^plan n -- n n )
   {: plan e:n :}
   plan TREE e OP-IF OP? if 3 1 exit then
   plan TREE e SPLICED-COUNT 0 ;

\ The COALESCE call's arguments from index at, each written by q, sep
\ between two, each SPLICED? one's in its place; the index after them.
: +SPLICED-BY ( ^plan n ^form n str [ ^plan n ^form -- ] -- n )
   {: plan call:n f:^ at:n sep:str q :} plan TREE {: state :}
   at state call NODE-A@ begin dup 0<> while
      {: i:n list:n :} state list NODE-A@ {: arg:n :}
      state arg SPLICED? if plan arg f i sep q RECURSE
      else
         i 0<> if plan sep SQL+ then
         plan arg f i ARG-FORM q execute i 1+
      then state list NODE-B@
   repeat drop ;

: COALESCE-BY+ ( ^plan n ^form [ ^plan n ^form -- ] -- )
   {: plan call:n f:^ q :}
   plan s" coalesce(" SQL+
   plan call f 0 s" ," q +SPLICED-BY drop plan s" )" SQL+ ;

: COALESCE+ ( ^plan n ^form -- )
   {: plan call:n f:^ :}
   plan TREE call SPLICED-COUNT 0= if
      plan s" NULL::jsonb" SQL+ exit
   then plan call f [: TERM-OF+ ;] COALESCE-BY+ ;

\ Native text e that is HOLDS-BUILT?, q writing each operand it may take.
: HOLDER-BY+ ( ^plan n ^form [ ^plan n ^form -- ] -- )
   {: plan e:n f:^ q :} plan TREE {: state :}
   f FORM-CHOSEN c@ {: k:n :}
   state e OP-STR OP? k 0<> or if
      plan state e k ARGUMENT@ f k ARG-FORM q execute exit
   then
   state e OP-IF OP? if plan e f q IF-BY+ else plan e f q COALESCE-BY+ then ;

: SHARE+ ( ^plan n -- )
   {: plan d:n :} plan PLAN-OUT @ plan PLAN-SHARE @ d + +INT ;

\ The plan's share of the byte limit and a comma: the first argument of
\ a function whose value can be longer than any one of its arguments.
: LIMIT+ ( ^plan -- )
   {: plan :} plan 0 SHARE+ plan s" ," SQL+ ;

: IRI-FUNCTION+ ( ^plan n ^form -- )
   {: plan call:n f:^ :} plan TREE {: state :}
   plan s" sparql.iri(" SQL+ plan LIMIT+
   plan state call 0 ARGUMENT@ f 0 ARG-FORM TERM-OF+ plan s" ," SQL+
   state SYNTAX-DECLARED-BASE @ {: base:n :}
   base 0= if plan s" NULL::text" SQL+
   else plan state base WHOLE-IRI$ STRING+ then
   plan s" )" SQL+ ;

: AGGREGATE-OF ( ^plan n -- ^aggregate-call )
   {: plan call:n :}
   plan PLAN-AGGREGATES @ plan call FIND-AGGREGATE VEC:AT ;

: AGGREGATE-SHAPE ( ^plan n -- n )
   {: plan call:n :}
   plan call FIND-AGGREGATE 0< if GENERIC exit then
   plan call AGGREGATE-OF AGGREGATE-CALL-NATIVE @ ;

: AGGREGATE+ ( ^plan n -- )
   {: plan call:n :}
   plan call AGGREGATE-OF {: a:^ :}
   a AGGREGATE-CALL-NATIVE @ {: k:n :} plan PLAN-OUT @ {: v:^ :}
   k 0< if v a AGGREGATE-CALL-SQL @ +REL exit then
   v plan k SHAPE@ SHAPE-OUT @ a AGGREGATE-CALL-SQL @ +APPLY ;

: LOWER+ ( ^plan str -- )
   {: plan text:str :} plan PLAN-OUT @ {: out:^ :}
   text str> 0 ?do
      dup i + c@ STR:ASCII-LOWER >U8 out +BYTE c!
   loop drop ;

\ The names NAMED+ writes with LIMIT+ first; CONCAT+ and IRI-FUNCTION+
\ write their own.
: GROWS? ( ^syntax n -- bool )
   NODE-OP@ {: op:n :} op OP-REPLACE OP-ENCODE-FOR-URI BETWEEN? ;

\ Whether the runtime function NAMED-BY+ calls for op is LANGUAGE sql, so
\ PostgreSQL may inline it.
: INLINED-OP? ( n -- bool )
   {: op:n :}
   op OP-REPLACE =  op OP-YEAR OP-DAY BETWEEN? or
   op OP-NOW OP-STRUUID BETWEEN? or  op OP-ISIRI OP-ISLITERAL BETWEEN? or
   op OP-REGEX = or ;

: NAMED-BY+ ( ^plan n ^form [ ^plan n ^form -- ] -- )
   {: plan call:n f:^ q :} plan TREE {: state :}
   plan s" sparql." SQL+ plan state call TEXT$ LOWER+
   state call NODE-OP@ INLINED-OP?
   if plan PLAN-OUT @ +OPEN-INLINED else plan s" (" SQL+ then
   state call GROWS? if plan LIMIT+ then
   plan state call NODE-A@ f 0 q EACH+
   plan s" )" SQL+ ;

: NAMED+ ( ^plan n ^form -- ) [: TERM-OF+ ;] NAMED-BY+ ;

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

: TERMS+ ( ^plan n ^form ^VEC:vector<n> [ ^plan n ^form -- ] -- )
   {: plan call:n f:^ places:^ q :} plan TREE {: state :}
   plan WORK-ARENA ARENA:MARK {: m0:n :}
   plan WORK-AL 0 [type] n VEC:NEW {: vars:^ :} vars places VEC:COUNT VEC:RESERVE-N
   plan WORK-ARENA ARENA:MARK {: m1:n :}
   0 state call NODE-A@ begin dup 0<> while
      {: j:n list:n :} state list NODE-A@ {: arg:n :}
      plan vars arg CONCAT-PLACE {: k:n new:bool :}
      k places j VEC:AT !
      new if
         k 0<> if plan s" ," SQL+ then
         plan arg f j ARG-FORM q execute
      then
      j 1+ state list NODE-B@
   repeat 2drop plan m0 m1 DROP-FORMS ;

\ The places, each from 1, comma separated.
: PLACES+ ( ^plan ^VEC:vector<n> -- )
   {: plan places:^ :}
   places VEC:COUNT 0 ?do
      i 0<> if plan s" ," SQL+ then
      plan PLAN-OUT @ places i VEC:AT @ 1+ +INT
   loop ;

: CONCAT-BY+ ( ^plan n ^form [ ^plan n ^form -- ] -- )
   {: plan call:n f:^ q :}
   plan WORK-ARENA ARENA:MARK {: m0:n :}
   plan WORK-AL plan TREE call CALL-COUNT [type] n VEC:NEW-N {: places:^ :}
   plan WORK-ARENA ARENA:MARK {: m1:n :}
   plan s" sparql.concat(" SQL+ plan LIMIT+
   plan s" ARRAY[" SQL+ plan call f places q TERMS+
   plan s" ]::jsonb[],ARRAY[" SQL+ plan places PLACES+ plan m0 m1 DROP-FORMS
   plan s" ]::int[])" SQL+ ;

: CONCAT+ ( ^plan n ^form -- ) [: TERM-OF+ ;] CONCAT-BY+ ;

\ The column of NESTED+'s sub-SELECT that f, a leaf, is read from.
: ONCE-COLUMN+ ( ^plan ^form -- )
   {: plan f:^ :}
   plan s" a.v" SQL+ plan PLAN-OUT @ f FORM-TEXT@ invert +INT ;

\ Native text e's term by the generic calls of its LCASE, UCASE and CONCAT.
: GENERIC-TEXT+ ( ^plan n ^form -- )
   {: plan e:n f:^ :} plan TREE {: state :}
   f FORM-TEXT@ 0< if
      plan PLAN-OUT @ s" sparql.term" +OPEN-CALL
      plan f ONCE-COLUMN+ plan s" )" SQL+ exit
   then
   f HOLDS-BUILT? if plan e f [: RECURSE ;] HOLDER-BY+ exit then
   f LEAF? if plan e f TERM-OF+ exit then
   state e OP-CONCAT OP? if
      plan e f [: RECURSE ;] CONCAT-BY+ exit
   then plan e f [: RECURSE ;] NAMED-BY+ ;

\ The IRI a function's call names, a headed one made whole once a plan.
: FUNCTION$ ( ^plan n -- str )
   {: plan call:n :} plan TREE {: state :}
   state call NODE-B@ {: iri:n :}
   state iri NODE-C@ 0= if state iri TEXT$ exit then
   plan iri DATATYPE@ DATATYPE-MEMBER-IRI @ ;

\ An IRI's call: sparql.cast is NULL for an IRI that is no xsd
\ constructor, which takes one argument.
: CONSTRUCTOR+ ( ^plan n ^form -- )
   {: plan call:n f:^ :} plan TREE {: state :}
   state call CALL-COUNT 1 <> if
      plan s" NULL::jsonb" SQL+ exit
   then
   plan s" sparql.cast(" SQL+ plan plan call FUNCTION$ STRING+
   plan s" ," SQL+ plan state call 0 ARGUMENT@ f 0 ARG-FORM TERM-OF+
   plan s" )" SQL+ ;

\ The binding of the call's one argument where it is native, followed
\ through the arms settled IFs choose by f, the call's form.
: NATIVE-ARGUMENT ( ^plan n ^form -- nullable<binding> )
   {: plan call:n f:^ :} plan TREE {: state :}
   state call CALL-COUNT 1 <> if NULLABLE:NONE exit then
   plan state call 0 ARGUMENT@ f 0 ARG-FORM RESOLVED nip nip MATCH nullable
      none OF NULLABLE:NONE exit ENDOF
      some OF ENDOF
   ;MATCH {: b:^ :}
   b BINDING-SHAPE @ 0< if NULLABLE:NONE else b NULLABLE:SOME then ;

: HOLDS@ ( ^plan ^binding -- holds )
   BINDING-SHAPE @ SHAPE@ SHAPE-HOLDS @ ;

\ Runs q, which appends an answer about b's term; where b may be
\ unbound, the answer is NULL there, as a function's of a NULL term is.
: ANSWER+ ( ^plan ^binding [ -- ] -- )
   {: plan b:^ q :}
   b BINDING-ALWAYS? if q execute exit then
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

\ Appends isIRI's, isURI's, isBlank's, isLiteral's or isNumeric's
\ answer where its native argument's holds settle it; whether it did.
: +KIND ( ^plan n ^form -- bool )
   {: plan call:n f:^ :}
   plan TREE call NODE-OP@ {: op:n :}
   op OP-ISIRI OP-ISNUMERIC BETWEEN? 0= if false exit then
   plan call f NATIVE-ARGUMENT MATCH nullable
      none OF false exit ENDOF
      some OF ENDOF
   ;MATCH {: b:^ :}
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
   plan TREE call OP-LANG OP? if
      list s" http://www.w3.org/1999/02/22-rdf-syntax-ns#langString"
      LISTED$? if s" " exit then
      s\" {\"type\":\"literal\",\"value\":\"\"}" exit
   then
   list VEC:COUNT 0= if s" " exit then
   list 0 VEC:AT DATATYPE-IRI @ {: d:str :}
   list d d ONLY$? if plan d IRI-TERM$ else s" " then ;

\ A string's term, plain or language-tagged, states no datatype.
: OWN-DATATYPE? ( ^plan n ^VEC:vector<datatype> -- bool )
   {: plan call:n list:^ :}
   plan TREE call OP-DATATYPE OP? 0= if false exit then
   list VEC:COUNT 2 < if false exit then
   list s" http://www.w3.org/2001/XMLSchema#string" LISTED$?
   if false exit then
   list s" http://www.w3.org/1999/02/22-rdf-syntax-ns#langString"
   LISTED$? 0= ;

: +OWN-DATATYPE ( ^plan ^binding -- )
   {: plan b:^ :}
   plan s" jsonb_build_object('type','uri','value',(" SQL+
   plan plan PLAN-OUT @ b +TERM plan s" )->>'datatype')" SQL+ ;

\ Appends DATATYPE's or LANG's term where its native argument's holds
\ settle it; whether it did.
: +KIND-TERM ( ^plan n ^form -- bool )
   {: plan call:n f:^ :}
   plan TREE call NODE-OP@ {: op:n :}
   op OP-DATATYPE <> op OP-LANG <> and if false exit then
   plan call f NATIVE-ARGUMENT MATCH nullable
      none OF false exit ENDOF
      some OF ENDOF
   ;MATCH {: b:^ :}
   plan b HOLDS@ MATCH holds
      any OF false ENDOF
      uris OF plan s" NULL::jsonb" SQL+ true ENDOF
      literals OF {: list:^ :}
         plan call list OWN-DATATYPE? if
            plan b [: plan b +OWN-DATATYPE ;] ANSWER+ true
         else plan b plan call list LITERAL-TERM$ TERM-ANSWERED+ then
      ENDOF
   ;MATCH ;

\ Appends DATATYPE = or != an IRI where the native argument's holds
\ settle it; whether it did.
: +DATATYPE-EQUAL ( ^plan n ^form -- bool )
   {: plan node:n f:^ :}
   plan node DATATYPE-PAIR {: call:n c:n :}
   call 0= if false exit then
   plan TREE node NODE-A@ call = if 0 else 1 then {: i:n :}
   plan call f i ARG-FORM NATIVE-ARGUMENT MATCH nullable
      none OF false exit ENDOF
      some OF ENDOF
   ;MATCH {: b:^ :}
   plan TREE c WHOLE-IRI$ {: iri:str :}
   plan TREE node OP-NE OP? {: negated:bool :}
   plan b HOLDS@ MATCH holds
      any OF false ENDOF
      uris OF plan s" NULL::boolean" SQL+ true ENDOF
      literals OF {: list:^ :}
         plan b list iri negated DATATYPE-EQUAL$ ANSWERED+
      ENDOF
   ;MATCH ;

: SURE-ARGUMENT ( ^plan n ^form -- nullable<binding> )
   {: plan call:n f:^ :}
   plan call f NATIVE-ARGUMENT MATCH nullable
      none OF NULLABLE:NONE exit ENDOF
      some OF ENDOF
   ;MATCH {: b:^ :}
   b BINDING-ALWAYS? if b NULLABLE:SOME else NULLABLE:NONE then ;

: STATIC-TEST$ ( ^plan n ^form -- str )
   {: plan t:n ft:^ :}
   plan t TEST-CALL {: call:n :}
   call 0= if s" " exit then
   ft call t <> if plan TREE t NODE-A@ call = if 0 else 1 then ARG-FORM then
   {: fc:^ :}
   plan call fc SURE-ARGUMENT MATCH nullable
      none OF s" " ENDOF
      some OF {: b:^ :} plan t b BINDING-SHAPE @ SHAPE-TEST$ ENDOF
   ;MATCH ;

: STATIC-CHOICE ( ^plan n ^form -- n )
   {: plan e:n f:^ :} plan TREE {: state :}
   state e NODE-K N-CALL <> if 0 exit then
   state e OP-IF OP? 0= if 0 exit then
   plan state e 0 ARGUMENT@ f 0 ARG-FORM STATIC-TEST$ ANSWER-CHOICE ;

: +CHOSEN ( ^plan n ^form -- bool )
   {: plan call:n f:^ :}
   f FORM-CHOSEN c@ {: k:n :}
   k 0= if false exit then
   plan plan TREE call k ARGUMENT@ f k ARG-FORM TERM-OF+ true ;

: CALL-TERM+ ( ^plan n ^form -- )
   {: plan call:n f:^ :} plan TREE {: state :}
   plan call f +KIND-TERM if exit then
   plan call f +CHOSEN if exit then
   state call NODE-OP@ {: op:n :}
   op BUILTIN-OP? 0= if plan call f CONSTRUCTOR+ exit then
   op OP-IF = if plan call f [: TERM-OF+ ;] IF-BY+ exit then
   op OP-COALESCE = if plan call f COALESCE+ exit then
   op OP-IRI OP-URI BETWEEN? if
      plan call f IRI-FUNCTION+ exit
   then
   state call AGGREGATE? if plan call AGGREGATE+ exit then
   op OP-CONCAT = if plan call f CONCAT+ exit then
   plan call f NAMED+ ;

\ The value of the arm the choice takes, q writing arm i's: an IF's by its
\ test, tail the ELSE where it is not empty; a COALESCE's first bound arm,
\ the last where none is.
: +CHOOSE ( ^plan ^chosen [ ^plan n -- ] str -- )
   {: plan c:^ q tail:str :}
   c CHOSEN-ARMS @ {: bs:^ :}
   c CHOSEN-TEST @ MATCH nullable
      none OF ENDOF
      some OF {: t:^ :}
         plan s" (CASE " SQL+ plan PLAN-OUT @ t +REL
         plan s"  WHEN true THEN " SQL+ plan 0 q execute
         plan s"  WHEN false THEN " SQL+ plan 1 q execute
         tail STR:LEN 0<> if plan s"  ELSE " SQL+ plan tail SQL+ then
         plan s"  END)" SQL+ exit
      ENDOF
   ;MATCH
   bs VEC:COUNT 1- {: last:n :}
   last 0= if plan 0 q execute exit then
   plan s" (CASE" SQL+
   last 0 ?do
      plan s"  WHEN " SQL+ plan bs i VEC:AT +IS-BOUND
      plan s"  THEN " SQL+ plan i q execute
   loop plan s"  ELSE " SQL+ plan last q execute plan s"  END)" SQL+ ;

\ `(c0 IS NOT NULL OR c1 IS NOT NULL ...)` of the spread's columns; an IF's
\ whether the arm it takes is bound, a COALESCE's whether any arm is.
: ANY-PART+ ( ^plan ^spread -- )
   {: plan sp:^ :}
   sp SPREAD-CHOSEN @ MATCH nullable
      none OF ENDOF
      some OF {: c:^ :}
         c CHOSEN-ARMS @ {: bs:^ :}
         c CHOSEN-TEST @ NULLABLE:SOME? if
            plan s" coalesce(" SQL+
            plan c [: bs swap VEC:AT +IS-BOUND ;] s" " +CHOOSE
            plan s" , false)" SQL+ exit
         then
         plan s" (" SQL+
         bs VEC:COUNT 0 ?do
            i 0<> if plan s"  OR " SQL+ then plan bs i VEC:AT +IS-BOUND
         loop plan s" )" SQL+ exit
      ENDOF
   ;MATCH
   plan s" (" SQL+
   sp PART-COUNT 0 ?do
      i 0<> if plan s"  OR " SQL+ then
      plan plan PLAN-OUT @ sp i PART-AT sp SPREAD-ALIAS @ +PART-UNDER
      plan s"  IS NOT NULL" SQL+
   loop plan s" )" SQL+ ;

\ Tests b's columns IS NOT NULL, never a slot's `present` column: that is
\ NULL in a row an OPTIONAL leaves out.
: +BINDING-BOUND ( ^plan ^binding -- )
   {: plan b:^ :}
   b BINDING-SPREAD @ MATCH nullable
      none OF ENDOF
      some OF {: sp:^ :} plan sp ANY-PART+ exit ENDOF
   ;MATCH
   plan s" (" SQL+ plan PLAN-OUT @ b +BINDING
   plan s"  IS NOT NULL)" SQL+ ;

: BOUND+ ( ^plan n -- )
   {: plan call:n :}
   plan plan TREE call 0 ARGUMENT@ VAR {: var:n :}
   plan plan PLAN-SCOPE @ var LOOKUP MATCH nullable
      none OF plan s" false" SQL+ ENDOF
      some OF {: b:^ :} plan b +IS-BOUND ENDOF
   ;MATCH ;

: STRING-ROOT ( ^plan -- n ) [: STRINGS? ;] ROOT-OF ;

\ Whether shape k holds IRIs alone or literals alone, so STR of its value
\ is its term's `value`: a blank node's STR is an error.
: NO-BLANKS? ( ^plan n -- bool )
   {: plan k:n :}
   k 0< if false exit then
   plan k SHAPE@ SHAPE-HOLDS @ MATCH holds
      any OF false ENDOF
      uris OF true ENDOF
      literals OF drop true ENDOF
   ;MATCH ;

\ STR of b's value, an IRI's text or a literal's lexical form: a text
\ column itself, else its term's `value`, by sparql.str where its shape may
\ hold a blank node.
: STR-LEAF+ ( ^plan ^binding -- )
   {: plan b:^ :} b BINDING-SHAPE @ {: k:n :}
   k 0< 0= if
      plan k STRINGS? if plan PLAN-OUT @ b +BINDING exit then
   then
   plan k NO-BLANKS? if plan s" ((" SQL+ else plan s" (sparql.str(" SQL+ then
   plan plan PLAN-OUT @ b +TERM plan s" )->>'value')" SQL+ ;

\ STR of a spread's value: the CASE of its set part's.
: STR-SPREAD+ ( ^plan ^spread -- )
   {: plan sp:^ :}
   plan s" (CASE" SQL+
   sp PART-COUNT 0 ?do
      plan sp i SPREAD-PART {: shape:n v:^ :}
      plan AL [type] binding ALLOC:NEW {: b:^ :}
      b -1 shape v s" " SET-BINDING
      plan s"  WHEN " SQL+ plan PLAN-OUT @ v +REL
      plan s"  IS NOT NULL THEN " SQL+ plan b STR-LEAF+
   loop plan s"  END)" SQL+ ;

\ STR of b's value; a choice's is the STR of the arm it takes, a
\ COALESCE's the first of its arms' where no STR of a value is NULL.
: STR-VALUE+ ( ^plan ^binding -- )
   {: plan b:^ :} b BINDING-SPREAD @ MATCH nullable
      none OF plan b STR-LEAF+ exit ENDOF
      some OF ENDOF
   ;MATCH {: sp:^ :}
   sp SPREAD-CHOSEN @ MATCH nullable
      none OF plan sp STR-SPREAD+ exit ENDOF
      some OF ENDOF
   ;MATCH {: c:^ :}
   c CHOSEN-ARMS @ {: bs:^ :}
   c CHOSEN-TEST @ NULLABLE:SOME? plan BLANKLESS? 0= or if
      plan c [: bs swap VEC:AT RECURSE ;] s" " +CHOOSE exit
   then
   plan s" coalesce(" SQL+
   bs VEC:COUNT 0 ?do
      i 0<> if plan s" ," SQL+ then plan bs i VEC:AT RECURSE
   loop plan s" )" SQL+ ;

\ q's text is copied to PLAN-OUT before its region ends, so the region has
\ its own stack: nothing q makes is read once q returns. It holds the
\ bindings STR-SPREAD+ makes per part.
: APART+ ( ^plan [ -- ] -- )
   {: plan q :}
   plan PLAN-OUT @ {: out:^ :} plan OWN-REGION {: rg:^ :}
   rg REGION-ALLOCATOR NEW-TRANSIENT {: ts:^ :} ts NEW-REL {: v:^ :}
   v plan PLAN-OUT ! plan ts q IN-TEXTS
   out plan PLAN-OUT ! out v +REL rg END-REGION ;

: STR-OF+ ( ^plan n ^form -- )
   {: plan e:n f:^ :} plan e f WORK-VALUE {: b:^ rg:^ m0:n m1:n :}
   plan b STR-VALUE+ plan rg m0 m1 END-WORK ;

\ LEAF? text e, each text it builds with a bound of its own, or a choice's
\ operand, which may be unbound or a literal a settled IF selects.
: LEAF+ ( ^plan n ^form -- )
   {: plan e0:n f0:^ :} plan TREE {: state :}
   f0 FORM-TEXT@ 0< if plan f0 ONCE-COLUMN+ exit then
   f0 FORM-UNBOUND? if plan s" NULL::text" SQL+ exit then
   plan e0 f0 RESOLVED drop {: e:n f:^ :}
   state e NODE-K {: k:n :}
   k N-LITERAL = if plan state e TEXT$ STRING+ exit then
   k N-CALL = if
      state e OP-STR OP? if
         state e 0 ARGUMENT@ {: a:n :} f 0 ARG-FORM {: fa:^ :}
         state a NODE-K N-CALL <> if plan a fa STR-OF+ exit then
         plan [: plan a fa STR-OF+ ;] APART+ exit
      then
   then
   plan e f VALUE-OF+ ;

: LEAF-BYTES+ ( ^plan n ^form -- )
   {: plan e:n f:^ :}
   plan TREE e NODE-K N-LITERAL = if
      plan PLAN-OUT @ plan TREE e TEXT$ STR:LEN +INT exit
   then
   plan s" octet_length(" SQL+ plan e f LEAF+ plan s" )" SQL+ ;

\ LEAF-BYTES+, 0 where e is NULL.
: HELD-BYTES+ ( ^plan n ^form -- )
   {: plan e:n f:^ :}
   f FORM-UNBOUND? if plan s" 0" SQL+ exit then
   plan TREE e NODE-K N-LITERAL = if plan e f LEAF-BYTES+ exit then
   plan s" coalesce(" SQL+ plan e f LEAF-BYTES+ plan s" ,0)" SQL+ ;

\ Native text e built with no bound.
: PLAIN+ ( ^plan n ^form -- )
   {: plan e:n f:^ :} plan TREE {: state :}
   f HOLDS-BUILT? if plan e f [: RECURSE ;] HOLDER-BY+ exit then
   f LEAF? if plan e f LEAF+ exit then
   state e OP-CONCAT OP? if
      plan s" (''" SQL+
      0 state e NODE-A@ begin dup 0<> while
         {: i:n list:n :} plan s" ||" SQL+
         plan state list NODE-A@ f i ARG-FORM recurse
         i 1+ state list NODE-B@
      repeat 2drop plan s" )" SQL+ exit
   then
   plan PLAN-OUT @ state e OP-LCASE OP?
   if s" sparql.lcase" else s" sparql.ucase" then +OPEN-CALL
   plan state e 0 ARGUMENT@ f 0 ARG-FORM recurse plan s" )" SQL+ ;

\ Runs q on each leaf of native text e that is BUILT?, a settled IF where the
\ arm it takes is, its place counted from at; the place after them.
: EACH-NESTED ( ^plan n ^form n [ ^plan n ^form n -- ] -- n )
   {: plan e:n f:^ at:n q :} plan TREE {: state :}
   f FORM-UNBOUND? if at exit then
   f FORM-CHOSEN c@ {: k:n :}
   f HOLDS-BUILT? if
      k 0<> state e OP-STR OP? or 0= if at exit then
      plan state e k ARGUMENT@ f k ARG-FORM at q RECURSE exit
   then
   f LEAF? if
      state plan e f RESOLVED 2drop BUILT? 0= if at exit then
      plan e f at q execute at 1+ exit
   then
   at 0 state e NODE-A@ begin dup 0<> while
      {: next:n i:n list:n :}
      plan state list NODE-A@ f i ARG-FORM next q RECURSE
      i 1+ state list NODE-B@
   repeat 2drop ;

: NESTED? ( ^plan n ^form -- bool ) 0 [: 2drop 2drop ;] EACH-NESTED 0<> ;

\ most, f's call's MOST-BYTES, kept as whether it is past. It stays right:
\ once f is made, only its FORM-TEXT@ changes, between 1 and a mark.
: KEPT-MOST ( n n ^form -- n )
   {: most:n past:n f:^ :}
   most past = if true f FORM-PAST! else true f FORM-WITHIN! then most ;

\ The most bytes native text e can have where its constants and booleans
\ settle that, else a number past the share.
: MOST-BYTES ( ^plan n ^form -- n )
   {: plan e:n f:^ :} plan TREE {: state :} plan PLAN-SHARE @ 1+ {: past:n :}
   f FORM-PAST? if past exit then
   f FORM-UNBOUND? if 0 exit then
   f FORM-TEXT@ 0= if past exit then
   state e NODE-K N-LITERAL = if state e TEXT$ STR:LEN past min exit then
   state e NODE-K N-CALL <> if past exit then
   f FORM-CHOSEN c@ {: k:n :}
   k 0<> if
      plan state e k ARGUMENT@ f k ARG-FORM RECURSE past f KEPT-MOST exit
   then
   state e OP-STR OP? if
      f 0 ARG-FORM {: c:^ :}
      c FORM-TEST? if 5 past min exit then
      plan state e 0 ARGUMENT@ c RECURSE past f KEPT-MOST exit
   then
   state e OP-IF OP? if
      plan state e 1 ARGUMENT@ f 1 ARG-FORM RECURSE
      plan state e 2 ARGUMENT@ f 2 ARG-FORM RECURSE max
      past f KEPT-MOST exit
   then
   f LEAF? if past exit then
   state e OP-CONCAT OP? 0= if
      plan state e 0 ARGUMENT@ f 0 ARG-FORM RECURSE 3 * past min
      past f KEPT-MOST exit
   then
   0 0 state e NODE-A@ begin dup 0<> while
      {: sum:n i:n list:n :}
      plan state list NODE-A@ f i ARG-FORM RECURSE sum + past min
      i 1+ state list NODE-B@
   repeat 2drop past f KEPT-MOST ;

\ Whether choice e, not settled or written apart, calls EXISTS.
: EXISTS-SIZED? ( ^plan n ^form -- bool )
   {: plan e:n f:^ :} plan TREE {: state :}
   state e NODE-K N-CALL <> if false exit then
   f FORM-CHOSEN c@ 0<> f FORM-TEXT@ 0< or if false exit then
   state e OP-IF OP? state e OP-COALESCE OP? or 0= if false exit then
   false state e [: EXISTS-LEAF ;] WALK ;

\ Whether e is STR, not written apart, whose argument calls EXISTS.
: EXISTS-STR? ( ^plan n ^form -- bool )
   {: plan e:n f:^ :} plan TREE {: state :}
   state e NODE-K N-CALL <> if false exit then
   state e OP-STR OP? 0= f FORM-TEXT@ 0< or if false exit then
   false state state e 0 ARGUMENT@ [: EXISTS-LEAF ;] WALK ;

\ `greatest(` of choice e's choices, IF's branches or COALESCE's arguments,
\ q writing each.
: GREATEST-BY+ ( ^plan n ^form [ ^plan n ^form -- ] -- )
   {: plan e:n f:^ q :} plan TREE {: state :}
   plan s" greatest(" SQL+
   state e OP-IF OP? if
      plan state e 1 ARGUMENT@ f 1 ARG-FORM q execute plan s" ," SQL+
      plan state e 2 ARGUMENT@ f 2 ARG-FORM q execute
   else plan e f 0 s" ," q +SPLICED-BY drop then
   plan s" )" SQL+ ;

: INTEGER-CAST? ( ^syntax n -- bool )
   {: state e:n :}
   state e NODE-OP@ 0<> if false exit then
   state state e NODE-B@ XSD-INTEGER$ IRI-IS?  state e CALL-COUNT 1 = and ;

\ The size of STR of e: native text's own, by q; else 0 where e is unbound,
\ 5 for a boolean, a settled IF's its branch's, an xsd:integer's argument's,
\ an EXISTS-SIZED? choice's the greatest of its choices', or its STR's bytes.
: STR-BYTES+ ( ^plan n ^form [ ^plan n ^form -- ] -- )
   {: plan e:n f:^ q :} plan TREE {: state :}
   f FORM-UNBOUND? if plan s" 0" SQL+ exit then
   f FORM-TEXT@ 0<> if plan e f q execute exit then
   f FORM-TEST? if plan PLAN-OUT @ 5 +INT exit then
   f FORM-CHOSEN c@ {: k:n :}
   k 0<> if plan state e k ARGUMENT@ f k ARG-FORM q RECURSE exit then
   plan e f EXISTS-SIZED? if plan e f [: q RECURSE ;] GREATEST-BY+ exit then
   state e NODE-K N-CALL = if
      state e INTEGER-CAST? if
         false state state e 0 ARGUMENT@ [: EXISTS-LEAF ;] WALK if
            plan state e 0 ARGUMENT@ f 0 ARG-FORM q RECURSE exit
         then
      then
   then
   plan e f WORK-VALUE {: b:^ rg:^ m0:n m1:n :}
   plan s" coalesce(octet_length(" SQL+ plan b STR-VALUE+
   plan s" ),0)" SQL+ plan rg m0 m1 END-WORK ;

\ The size of native text e, at least the bytes of every text its build
\ makes; LCASE's and UCASE's is cut so no depth overflows a bigint.
: MAX-BYTES+ ( ^plan n ^form [ ^plan n ^form -- ] -- )
   {: plan e:n f:^ q :} plan TREE {: state :}
   plan e f MOST-BYTES {: most:n :}
   most plan PLAN-SHARE @ <= if plan PLAN-OUT @ most +INT exit then
   f FORM-CHOSEN c@ {: k:n :}
   k 0<> f FORM-TEXT@ 0 > and if
      false state e [: EXISTS-LEAF ;] WALK if
         plan state e k ARGUMENT@ f k ARG-FORM q recurse exit
      then
   then
   plan e f EXISTS-SIZED? if
      plan e f [: [: HELD-BYTES+ ;] RECURSE ;] GREATEST-BY+ exit
   then
   plan e f EXISTS-STR? if
      plan state e 0 ARGUMENT@ f 0 ARG-FORM
      [: [: HELD-BYTES+ ;] RECURSE ;] STR-BYTES+ exit
   then
   f HOLDS-BUILT? if
      state e OP-COALESCE OP? if
         plan s" (0::bigint+" SQL+
         plan e f 0 s" +" [: [: HELD-BYTES+ ;] RECURSE ;] +SPLICED-BY drop
         plan s" )" SQL+ exit
      then
      state e OP-IF OP? f FORM-CHOSEN c@ 0= and {: tested:bool :}
      tested if plan s" coalesce(" SQL+ then
      plan e f [: [: HELD-BYTES+ ;] RECURSE ;] HOLDER-BY+
      tested if plan s" ,0)" SQL+ then exit
   then
   state e NODE-K N-CALL = state e OP-SUBSTR OP? and f FORM-TEXT@ 0 > and if
      false state state e 0 ARGUMENT@ [: EXISTS-LEAF ;] WALK if
         plan state e 0 ARGUMENT@ f 0 ARG-FORM q recurse exit
      then
   then
   f LEAF? if plan e f q execute exit then
   state e OP-CONCAT OP? if
      plan s" (0::bigint" SQL+
      0 state e NODE-A@ begin dup 0<> while
         {: i:n list:n :} plan s" +" SQL+
         plan state list NODE-A@ f i ARG-FORM q recurse
         i 1+ state list NODE-B@
      repeat 2drop plan s" )" SQL+ exit
   then
   plan s" least(3::bigint*" SQL+
   plan state e 0 ARGUMENT@ f 0 ARG-FORM q recurse
   plan s" ," SQL+ plan 1 SHARE+ plan s" )" SQL+ ;

\ Whether e may hold an EXISTS's SQL: it calls one, or an `AS` of the query
\ does, whose value a variable may copy.
: HOLDS-EXISTS? ( ^syntax n -- bool )
   {: state e:n :}
   false state e [: EXISTS-LEAF ;] WALK if true exit then
   state SYNTAX-NODES @ SEG-COUNT 1 ?do
      state i NODE-K {: k:n :}
      k N-BIND = k N-ALIAS = or if
         false state state i NODE-A@ [: EXISTS-LEAF ;] WALK
         if true unloop exit then
      then
   loop false ;

\ Whether a BUILDS? call from node top on has a BUILT? argument.
: NESTS? ( ^syntax n -- bool )
   {: state top:n :}
   top begin dup 0<> while
      {: e:n :}
      state e BUILT? 0= if false exit then
      state e NODE-PARTS {: one:n two:n three:n next:n :}
      state e BUILDS? next 0<> and if state next BUILT? if true exit then then
      state one RECURSE if true exit then
      state two RECURSE if true exit then
      state three RECURSE if true exit then
      next
   repeat drop false ;

\ Native text e, not LEAF? and not VOLATILE?, its size, build and generic
\ call each written.
: BOUNDED+ ( ^plan n ^form -- )
   {: plan e:n f:^ :}
   plan s" CASE WHEN " SQL+ plan e f [: LEAF-BYTES+ ;] MAX-BYTES+
   plan s" <=" SQL+ plan 0 SHARE+ plan s"  THEN " SQL+ plan e f PLAIN+
   plan s"  ELSE (" SQL+ plan e f GENERIC-TEXT+
   plan s" )->>'value' END" SQL+ ;

\ Native text e, VOLATILE?, as its generic call's value.
: CALL-VALUE+ ( ^plan n ^form -- )
   {: plan e:n f:^ :}
   plan s" ((" SQL+ plan e f GENERIC-TEXT+ plan s" )->>'value')" SQL+ ;

\ Leaf e as column vK of the sub-SELECT, K its place, written as itself: its
\ mark is cleared first.
: ONCE-VALUE+ ( ^plan n ^form n -- )
   {: plan e:n f:^ k:n :}
   k 0<> if plan s" ," SQL+ then
   1 f FORM-TEXT! plan e f LEAF+ plan s"  AS v" SQL+ plan PLAN-OUT @ k +INT ;

\ Native text e, NESTED?, so that a nest of such texts grows linearly.
: NESTED+ ( ^plan n ^form -- )
   {: plan e:n f:^ :}
   plan TREE {: state :}
   state e VOLATILE? if plan e f CALL-VALUE+ exit then
   state e HOLDS-EXISTS? state state e NODE-A@ NESTS? 0= and if
      plan s" (" SQL+ plan e f BOUNDED+ plan s" )" SQL+ exit
   then
   plan e f 0 [: invert swap FORM-TEXT! 2drop ;] EACH-NESTED drop
   plan s" (SELECT " SQL+ plan e f BOUNDED+ plan s"  FROM (SELECT " SQL+
   plan e f 0 [: ONCE-VALUE+ ;] EACH-NESTED plan swap CHECK-WIDTH
   plan s"  OFFSET 0) AS a)" SQL+ ;

\ Whether native text e's MOST-BYTES is at most the share.
: FITS-SHARE? ( ^plan n ^form -- bool )
   {: plan e:n f:^ :}
   f FORM-WITHIN? if true exit then
   plan e f MOST-BYTES plan PLAN-SHARE @ <= ;

\ Native text e as SQL text.
: TEXT+ ( ^plan n ^form -- )
   {: plan e:n f:^ :}
   f LEAF? if plan e f LEAF+ exit then
   plan e f FITS-SHARE? if plan e f PLAIN+ exit then
   plan e f NESTED? if plan e f NESTED+ exit then
   plan TREE e VOLATILE? if plan e f CALL-VALUE+ exit then
   plan s" (" SQL+ plan e f BOUNDED+ plan s" )" SQL+ ;

\ text as a LIKE pattern, `\`, `%` and `_` escaped, `%` before unless it
\ starts and after unless it ends; in the syntax arena, as the plan keeps it.
: PATTERN$ ( ^plan str bool bool -- str )
   {: plan text:str starts:bool ends:bool :}
   plan TREE SYNTAX-ARENA @ ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: out:^ :}
   out text STR:LEN 2 * 2 + VEC:RESERVE-N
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
: SUFFIX+ ( ^plan n ^form -- )
   {: plan b:n f:^ :}
   plan s" '%'||replace(replace(replace(" SQL+ plan b f TEXT+
   plan s" ,E'\\',E'\\\\'),'%',E'\\%'),'_',E'\\_')" SQL+ ;

\ LEAF? text e COLLATE "pg_unicode_fast".
: COLLATED+ ( ^plan n ^form -- )
   {: plan e:n f:^ :}
   plan e f LEAF+ plan s\"  COLLATE \"pg_unicode_fast\"" SQL+ ;

\ Whether native text e is LCASE or UCASE of a LEAF? text.
: CASED? ( ^plan n ^form -- bool )
   {: plan e:n f:^ :}
   f LEAF? if false exit then
   plan TREE e NODE-OP@ OP-UCASE OP-LCASE BETWEEN? 0= if false exit then
   f 0 ARG-FORM LEAF? ;

\ CASED? e as lower or upper of its text COLLATE "pg_unicode_fast",
\ unbounded.
: CASED+ ( ^plan n ^form -- )
   {: plan e:n f:^ :} plan TREE {: state :}
   state e OP-LCASE OP? if plan s" lower(" SQL+ else plan s" upper(" SQL+ then
   plan state e 0 ARGUMENT@ f 0 ARG-FORM COLLATED+ plan s" )" SQL+ ;

\ Appends CASED+ of e when CASED?, and answers whether it did.
: +CASED ( ^plan n ^form -- bool )
   {: plan e:n f:^ :}
   plan e f CASED? dup if plan e f CASED+ then ;

\ Appends `(upper(lower(t)) op upper(lower(r)) AND CASED+ op r)`, t and r
\ COLLATE "pg_unicode_fast", right appending r: the first holds wherever the
\ second does and reads an index.
: CASED-TEST+ ( ^plan n ^form str [ -- ] -- )
   {: plan e:n f:^ op:str right :}
   plan s" (upper(lower(" SQL+
   plan plan TREE e 0 ARGUMENT@ f 0 ARG-FORM COLLATED+
   plan s" ))" SQL+ plan op SQL+ plan s" upper(lower(" SQL+ right execute
   plan s\"  COLLATE \"pg_unicode_fast\")) AND " SQL+
   plan e f CASED+ plan op SQL+ right execute
   plan s" )" SQL+ ;

\ x, CASED? e's argument else e, and its binding's `fragments` where text
\ is not ASCII?, which pg_trgm drops under ctype C; else empty.
: FRAGMENTED ( ^plan n ^form str -- n ^form str )
   {: plan e:n f:^ text:str :}
   plan e f CASED? if plan TREE e 0 ARGUMENT@ f 0 ARG-FORM else e f then
   {: x:n fx:^ :} x fx
   text STR:ASCII?  fx LEAF? 0= or  fx FORM-TEXT@ 0< or  fx FORM-UNBOUND? or
   if s" " exit then
   plan x fx RESOLVED nip nip MATCH nullable
      none OF s" " ENDOF
      some OF BINDING-FRAGMENTS @ ENDOF
   ;MATCH ;

\ Appends `fr($L,true)`, $L text's parameter.
: SOUGHT+ ( ^plan str str -- )
   {: plan fr:str text:str :}
   plan PLAN-OUT @ fr +OPEN-CALL plan text STRING+ plan s" ,true)" SQL+ ;

\ Appends `CASE WHEN fr($L,true) IS NULL THEN ` unless fr is empty.
: +FRAGMENTS-WHEN ( ^plan str str -- )
   {: plan fr:str text:str :}
   fr STR:LEN 0= if exit then
   plan s" CASE WHEN " SQL+ plan fr text SOUGHT+
   plan s"  IS NULL THEN " SQL+ ;

\ Appends ` ELSE (fr(x,false) @> fr($L,true) AND `, x LEAF? text.
: FRAGMENTS-ELSE+ ( ^plan str str n ^form -- )
   {: plan fr:str text:str x:n fx:^ :}
   plan s"  ELSE (" SQL+ plan PLAN-OUT @ fr +OPEN-CALL plan x fx LEAF+
   plan s" ,false) @> " SQL+ plan fr text SOUGHT+ plan s"  AND " SQL+ ;

\ The test with a literal second argument as a LIKE pattern.
: LITERAL-LIKE+ ( ^plan n ^form -- )
   {: plan call:n f:^ :} plan TREE {: state :}
   state call OP-STRSTARTS OP? {: starts:bool :}
   state call OP-STRENDS OP? {: ends:bool :}
   state state call 1 ARGUMENT@ TEXT$ {: text:str :}
   plan text starts ends PATTERN$ {: pattern:str :}
   state call 0 ARGUMENT@ {: a:n :}  f 0 ARG-FORM {: fa:^ :}
   plan a fa text FRAGMENTED {: x:n fx:^ fr:str :}
   plan fr text +FRAGMENTS-WHEN
   plan a fa CASED? {: cased:bool :}
   cased if
      plan a fa s"  LIKE " [: plan pattern STRING+ ;] CASED-TEST+
   else
      plan s" (" SQL+
      fa LEAF? if plan a fa COLLATED+ else plan a fa TEXT+ then
      plan s"  LIKE " SQL+ plan pattern STRING+ plan s" )" SQL+
   then
   fr STR:LEN 0= if exit then
   plan fr text x fx FRAGMENTS-ELSE+
   cased if plan a fa CASED+ else plan a fa COLLATED+ then
   plan s"  LIKE " SQL+ plan pattern STRING+ plan s" ) END" SQL+ ;

: POSITION+ ( ^plan n ^form n ^form bool -- )
   {: plan a:n fa:^ b:n fb:^ starts:bool :}
   starts if plan s" starts_with(" SQL+ else plan s" (strpos(" SQL+ then
   plan a fa TEXT+ plan s" ," SQL+ plan b fb TEXT+
   starts if plan s" )" SQL+ else plan s" )>0)" SQL+ then ;

: TEXT-TEST+ ( ^plan n ^form -- )
   {: plan call:n f:^ :} plan TREE {: state :}
   state call 0 ARGUMENT@ {: a:n :}  state call 1 ARGUMENT@ {: b:n :}
   f 0 ARG-FORM {: fa:^ :}  f 1 ARG-FORM {: fb:^ :}
   state b NODE-K N-LITERAL = if plan call f LITERAL-LIKE+ exit then
   state call OP-STRENDS OP? if
      plan s" (" SQL+ plan a fa TEXT+ plan s"  LIKE " SQL+
      plan b fb SUFFIX+ plan s" )" SQL+ exit
   then
   plan a fa b fb state call OP-STRSTARTS OP? POSITION+ ;

\ `~` of the text and the operand of the pattern and flags, '' if none.
: REGEX-TEST+ ( ^plan n ^form -- )
   {: plan call:n f:^ :} plan TREE {: state :}
   plan s" (" SQL+ plan state call 0 ARGUMENT@ f 0 ARG-FORM LEAF+
   plan s\"  COLLATE \"pg_unicode_fast\" ~ sparql.regex_operand(" SQL+
   plan state state call 1 ARGUMENT@ TEXT$ STRING+ plan s" ," SQL+
   state call CALL-COUNT 3 = if state state call 2 ARGUMENT@ TEXT$
   else s" " then {: flags:str :}
   plan flags STRING+ plan s" ))" SQL+ ;

\ Appends coalesce's `,false)`, `,true)` where negated.
: MISSED+ ( ^plan bool -- )
   {: plan negated:bool :}
   plan s" ," SQL+ plan negated BOOL>SQL SQL+ plan s" )" SQL+ ;

: CONDITION? ( ^plan n -- bool )
   {: plan e:n :} plan PLAN-CONDITION @ e = ;

\ Appends e's `(k = in(c))` in a condition, else `coalesce(k = in(c),false)`,
\ `<>` and `true` where negated, of IRI binding k and IRI c; whether it did.
: +IRI-EQUAL ( ^plan n n n bool -- bool )
   {: plan e:n a:n b:n negated:bool :}
   plan a b IRI-PAIR {: c:n :} MATCH nullable
      none OF false exit ENDOF
      some OF ENDOF
   ;MATCH {: k:^ :}
   negated 0= plan e CONDITION? and if
      plan PLAN-OUT @ {: out:^ :}
      plan s" (" SQL+ plan out k +OPEN-GUARD plan out k +BARE
      plan s"  = " SQL+ plan out 0 k BINDING-SHAPE @ c NULLABLE:NONE +NATIVE
      out k +CLOSE-GUARD plan s" )" SQL+ true exit
   then
   negated if s"  <> " else s"  = " then {: op:str :}
   plan k [:
      plan s" coalesce(" SQL+ plan PLAN-OUT @ k +BINDING plan op SQL+
      plan plan PLAN-OUT @ 0 k BINDING-SHAPE @ c NULLABLE:NONE +NATIVE
      plan negated MISSED+
   ;] ANSWER+ true ;

\ Appends e's `(a = b)` of IRIs a and b of one root, of forms fa and fb; in
\ a condition as a join meets them, which is empty for one column twice.
: SAME-IRIS+ ( ^plan n n ^form n ^form -- )
   {: plan e:n a:n fa:^ b:n fb:^ :} plan PLAN-OUT @ {: out:^ :}
   plan a fa WORK-VALUE {: x:^ rx:^ m0:n m1:n :}
   plan b fb WORK-VALUE {: y:^ ry:^ m2:n m3:n :}
   plan e CONDITION? if plan x y SAME-SQL else plan PLAN-EMPTY @ then
   {: eq:^ :}
   plan s" (" SQL+
   eq EMPTY? if out x +BINDING plan s"  = " SQL+ out y +BINDING
   else out eq +REL then plan s" )" SQL+
   plan ry m2 m3 END-WORK plan rx m0 m1 END-WORK ;

\ Whether `=`, `!=` or sameTerm e compares native operands of shapes x
\ and y that hold no one term, IRIs alone but for sameTerm.
: DISJOINT? ( ^plan n n n -- bool )
   {: plan e:n x:n y:n :}
   x 0< y 0< or if false exit then
   plan TREE e OP-SAMETERM OP? 0= if
      plan x IRIS? 0= if false exit then
      plan y IRIS? 0= if false exit then
   then
   plan x s" " y s" " KINDS-COMPATIBLE? 0= ;

\ Appends the bound tests of x and y, ANDed, leaving out an always bound
\ one; one of them may be unbound.
: +BOUND-TESTS ( ^plan ^binding ^binding -- )
   {: plan x:^ y:^ :}
   x BINDING-ALWAYS? if plan y +BINDING-BOUND exit then
   y BINDING-ALWAYS? if plan x +BINDING-BOUND exit then
   plan s" (" SQL+ plan x +BINDING-BOUND plan s"  AND " SQL+
   plan y +BINDING-BOUND plan s" )" SQL+ ;

\ Appends `=`, `!=` or sameTerm e of operands a and b of form f, of
\ shapes x and y, where DISJOINT? holds; whether it did. In a condition
\ `=` and sameTerm are false and `!=` the operands' bound test; elsewhere
\ NULL where an operand is unbound, else false, true for `!=`.
: +DISJOINT-EQUAL ( ^plan n n n ^form n n -- bool )
   {: plan e:n a:n b:n f:^ x:n y:n :}
   plan e x y DISJOINT? 0= if false exit then
   plan TREE e OP-NE OP? {: negated:bool :}
   plan e CONDITION? {: held:bool :}
   negated 0= held and if plan s" false" SQL+ true exit then
   plan a f 0 ARG-FORM WORK-VALUE {: va:^ ra:^ m0:n m1:n :}
   plan b f 1 ARG-FORM WORK-VALUE {: vb:^ rb:^ m2:n m3:n :}
   va BINDING-ALWAYS? vb BINDING-ALWAYS? and if
      plan negated BOOL>SQL SQL+
   else held if plan va vb +BOUND-TESTS else
      plan s" (CASE WHEN " SQL+ plan va vb +BOUND-TESTS plan s"  THEN " SQL+
      plan negated BOOL>SQL SQL+ plan s"  END)" SQL+
   then then
   plan rb m2 m3 END-WORK plan ra m0 m1 END-WORK true ;

\ +DISJOINT-EQUAL of comparison e of form f; whether it appended. Most
\ pairs it meets are not both native, so their shapes are tested first.
: DISJOINT-PAIR+ ( ^plan n ^form -- bool )
   {: plan e:n f:^ :}
   f 0 ARG-FORM FORM-SHAPE@ dup 0< if drop false exit then
   f 1 ARG-FORM FORM-SHAPE@ dup 0< if 2drop false exit then
   {: x:n y:n :} plan TREE {: state :}
   plan e state e NODE-A@ state e NODE-B@ f x y +DISJOINT-EQUAL ;

\ Appends sameTerm of IRIs of one root, or of an IRI binding and an IRI;
\ whether it did.
: +SAME-TERM ( ^plan n ^form -- bool )
   {: plan call:n f:^ :} plan TREE {: state :}
   state call OP-SAMETERM OP? 0= if false exit then
   state call 0 ARGUMENT@ state call 1 ARGUMENT@ {: a:n b:n :}
   plan call a b f f 0 ARG-FORM FORM-SHAPE@ f 1 ARG-FORM FORM-SHAPE@
   +DISJOINT-EQUAL if true exit then
   plan call f SAME-IRIS? if
      plan call a f 0 ARG-FORM b f 1 ARG-FORM SAME-IRIS+ true exit
   then plan call a b false +IRI-EQUAL ;

: CALL-TEST+ ( ^plan n ^form -- )
   {: plan call:n f:^ :} plan TREE {: state :}
   state call EXISTS-CALL? if plan call EXISTS+ exit then
   state call OP-BOUND OP? if plan call BOUND+ exit then
   plan call f +KIND if exit then
   plan call f TEXT-TEST? if plan call f TEXT-TEST+ exit then
   plan call f REGEX-TEST? if plan call f REGEX-TEST+ exit then
   plan call f +SAME-TERM if exit then
   plan call f NAMED+ ;

: LOGICAL? ( ^plan n -- bool )
   {: plan e:n :}
   plan TREE e NODE-K N-BINARY <> if false exit then
   plan TREE e NODE-OP@ {: op:n :} op OP-OR OP-AND BETWEEN? ;

\ e's test by its form f; for none, by one made here and dropped after.
: ARM-TEST+ ( ^plan n nullable<form> -- )
   {: plan e:n f :}
   f MATCH nullable
      none OF ENDOF
      some OF {: held:^ :} plan e held TEST-OF+ exit ENDOF
   ;MATCH
   plan WORK-ARENA {: work:^ :}
   work ARENA:MARK {: m0:n :} plan e FORM-OF {: g:^ :}
   work ARENA:MARK {: m1:n :} plan e g TEST-OF+ plan m0 m1 DROP-FORMS ;

\ The test of node by its form f, none where none is held. The arms of `&&`
\ or `||` in a condition are in it too.
: LOGICAL+ ( ^plan n nullable<form> -- )
   {: plan node:n f :} plan TREE {: state :}
   plan node LOGICAL? 0= if plan node f ARM-TEST+ exit then
   f MATCH nullable
      none OF NULLABLE:NONE NULLABLE:NONE ENDOF
      some OF {: g:^ :} g 0 FORM-ARM g 1 FORM-ARM ENDOF
   ;MATCH {: fa fb :}
   plan node CONDITION? {: held:bool :}
   state node NODE-A@ {: a:n :} state node NODE-B@ {: b:n :}
   held if a plan PLAN-CONDITION ! then
   plan s" (" SQL+ plan a fa recurse
   state node OP-AND OP? if plan s"  AND " SQL+
   else plan s"  OR " SQL+ then
   held if b plan PLAN-CONDITION ! then
   plan b fb recurse plan s" )" SQL+ ;

\ Appends `(NOT ` when the operator is the negative one.
: NEGATED+ ( ^plan n n -- bool )
   {: plan node:n negative:n :}
   plan TREE node negative OP?
   dup if plan s" (NOT " SQL+ then ;

\ +NATIVE into the statement: operand e of form fe in class c beside native
\ shape y, a native e written from fe.
: NATIVE+ ( ^plan n n n ^form -- )
   {: plan c:n y:n e:n fe:^ :}
   fe FORM-SHAPE@ 0< if plan plan PLAN-OUT @ c y e NULLABLE:NONE +NATIVE exit then
   plan e fe WORK-VALUE {: b:^ rg:^ m0:n m1:n :}
   plan plan PLAN-OUT @ c y e b NULLABLE:SOME +NATIVE
   plan rg m0 m1 END-WORK ;

\ Appends `x <= e AND x <> o`, `>=` for op `>` or `>=`, of the edges of
\ `x op d`, x a number of form fx and d a float or double literal, y the
\ native shape.
: EDGE+ ( ^plan n n ^form n str -- )
   {: plan y:n x:n fx:^ d:n op:str :}
   plan NUMERIC y x fx NATIVE+
   op s" <" STR:STARTS-WITH? if s"  <= " else s"  >= " then {: test:str :}
   plan test SQL+ plan plan PLAN-OUT @ s" sparql.promoted_edge" d op +EDGE-CALL
   plan s"  AND " SQL+ plan NUMERIC y x fx NATIVE+ plan s"  <> " SQL+
   plan plan PLAN-OUT @ s" sparql.promoted_open" d op +EDGE-CALL ;

\ Appends `(x op d)`, number x of form fx promoted as SPARQL does to the
\ type of float or double literal d; y the native shape.
: PROMOTED+ ( ^plan n n ^form n str -- )
   {: plan y:n x:n fx:^ d:n op:str :}
   op s" <>" STR:= if
      plan s" (NOT " SQL+ plan y x fx d s" =" RECURSE plan s" )" SQL+ exit
   then
   plan s" (" SQL+
   op s" =" STR:= if
      plan y x fx d s" >=" EDGE+ plan s"  AND " SQL+
      plan y x fx d s" <=" EDGE+
   else plan y x fx d op EDGE+ then
   plan s" )" SQL+ ;

\ Appends `(a = m)` of operands a and m of forms fa and fm in class c, y
\ the native shape, by PROMOTED+ where one is a float or double literal.
: IN-MEMBER+ ( ^plan n n n ^form n ^form -- )
   {: plan c:n y:n a:n fa:^ m:n fm:^ :}
   plan m FLOATING? if plan y a fa m s" =" PROMOTED+ exit then
   plan a FLOATING? if plan y m fm a s" =" PROMOTED+ exit then
   plan s" (" SQL+ plan c y a fa NATIVE+ plan s"  = " SQL+
   plan c y m fm NATIVE+ plan s" )" SQL+ ;

\ `(a = m1 OR ...)`, under NOT for NOT IN, of `a IN (list)` of form f in
\ class c, y the native shape.
: IN-MEMBERS+ ( ^plan n ^form n n -- )
   {: plan node:n f:^ c:n y:n :} plan TREE {: state :}
   plan node OP-NOT-IN NEGATED+ {: negated:bool :}
   state node NODE-A@ {: a:n :} f 0 ARG-FORM {: fa:^ :}
   state node NODE-B@ {: list:n :}
   plan s" (" SQL+
   1 list begin dup 0<> while
      {: i:n each:n :}
      each list <> if plan s"  OR " SQL+ then
      plan c y a fa state each NODE-A@ f i ARG-FORM IN-MEMBER+
      i 1+ state each NODE-B@
   repeat 2drop plan s" )" SQL+
   negated if plan s" )" SQL+ then ;

\ `(a IN (list))` or NOT IN of the node's native operands in class c, f
\ its form; IN-MEMBERS+ where one is a float or double literal.
: NATIVE-IN+ ( ^plan n ^form n -- )
   {: plan node:n f:^ c:n :} plan TREE {: state :}
   f IN-SHAPE {: y:n :}
   plan state node NODE-A@ FLOATING? plan node FLOATING-MEMBER? or if
      plan node f c y IN-MEMBERS+ exit
   then
   plan s" (" SQL+ plan c y state node NODE-A@ f 0 ARG-FORM NATIVE+
   state node OP-NOT-IN OP? if plan s"  NOT" SQL+ then
   plan s"  IN (" SQL+
   state node NODE-B@ {: list:n :}
   1 list begin dup 0<> while
      {: i:n each:n :}
      each list <> if plan s" ," SQL+ then
      plan c y state each NODE-A@ f i ARG-FORM NATIVE+
      i 1+ state each NODE-B@
   repeat 2drop plan s" ))" SQL+ ;

\ Appends `(k IN (in(c1),...))` in a condition, else coalesced to false, NOT
\ IN and `true` where negated, of `a IN (list)` of form f, k IRI-bound;
\ whether it did.
: +IRI-IN ( ^plan n ^form -- bool )
   {: plan node:n f:^ :}
   plan node IRI-IN-VAR MATCH nullable
      none OF false exit ENDOF
      some OF ENDOF
   ;MATCH {: k:^ :}
   plan TREE node OP-NOT-IN OP? {: negated:bool :}
   negated 0= plan node CONDITION? and if
      plan node f 0 NATIVE-IN+ true exit
   then
   plan k [:
      plan s" coalesce(" SQL+ plan node f 0 NATIVE-IN+ plan negated MISSED+
   ;] ANSWER+ true ;

: +TERM-IN ( ^plan n ^form -- bool )
   {: plan node:n f:^ :} plan TREE {: state :}
   state node IRI-LIST? 0= if false exit then
   plan s" (" SQL+ plan state node NODE-A@ f 0 ARG-FORM TERM-OF+
   state node OP-NOT-IN OP?
   if plan s"  NOT IN (" SQL+ else plan s"  IN (" SQL+ then
   plan state node NODE-B@ f 1 EXPRESSIONS+ plan s" ))" SQL+ true ;

: IN+ ( ^plan n ^form -- )
   {: plan node:n f:^ :} plan TREE {: state :}
   plan node f IN-CLASS {: c:n :}
   c 0<> if plan node f c NATIVE-IN+ exit then
   plan node KEYED-NOT-IN+ if exit then
   plan node f +IRI-IN if exit then
   plan node f +TERM-IN if exit then
   plan node OP-NOT-IN NEGATED+ {: negated:bool :}
   plan s" sparql.in(" SQL+
   plan state node NODE-A@ f 0 ARG-FORM TERM-OF+
   plan s" ,ARRAY[" SQL+
   plan state node NODE-B@ f 1 EXPRESSIONS+
   plan s" ]::jsonb[])" SQL+
   negated if plan s" )" SQL+ then ;

\ The operator's two terms and the call's `)`.
: OPERANDS+ ( ^plan n ^form -- )
   {: plan node:n f:^ :} plan TREE {: state :}
   plan state node NODE-A@ f 0 ARG-FORM TERM-OF+ plan s" ," SQL+
   plan state node NODE-B@ f 1 ARG-FORM TERM-OF+ plan s" )" SQL+ ;

\ +CASED of e in `<>` with constant o, else NATIVE+: cased, e's collation
\ would bar an index on a column o and, right of an ordered one, clash with
\ "C".
: COMPARED+ ( ^plan n n n ^form n bool -- )
   {: plan c:n y:n e:n fe:^ o:n ordered:bool :}
   ordered 0= c TEXTUAL = and plan TREE o CONSTANT? and if
      plan e fe +CASED if exit then
   then
   plan c y e fe NATIVE+ ;

\ Appends CASED-TEST+ by `=` of CASED? e and constant o of form fo, as the
\ fragments CASE where o is a literal, and answers whether it did.
: +CASED-EQUAL ( ^plan n n ^form n ^form -- bool )
   {: plan y:n e:n fe:^ o:n fo:^ :} plan TREE {: state :}
   state o CONSTANT? 0= if false exit then
   plan e fe CASED? 0= if false exit then
   state o NODE-K N-LITERAL = if state o TEXT$ else s" " then {: text:str :}
   plan e fe text FRAGMENTED {: x:n fx:^ fr:str :}
   plan fr text +FRAGMENTS-WHEN
   plan e fe s"  = " [: plan TEXTUAL y o fo NATIVE+ ;] CASED-TEST+
   fr STR:LEN 0= if true exit then
   plan fr text x fx FRAGMENTS-ELSE+
   plan e fe CASED+ plan s"  = " SQL+ plan TEXTUAL y o fo NATIVE+
   plan s" ) END" SQL+ true ;

\ Only the left operand takes COLLATE "C": explicit, it decides the
\ operator's collation over the right's implicit one.
: NATIVE-PAIR+ ( ^plan n ^form n str bool -- )
   {: plan node:n f:^ c:n op:str ordered:bool :} plan TREE {: state :}
   f PAIR-SHAPE {: y:n :}
   state node NODE-A@ {: a:n :} state node NODE-B@ {: b:n :}
   f 0 ARG-FORM {: fa:^ :} f 1 ARG-FORM {: fb:^ :}
   plan b FLOATING? if plan y a fa b op PROMOTED+ exit then
   plan a FLOATING? if plan y b fb a op MIRRORED PROMOTED+ exit then
   ordered 0= c TEXTUAL = and state node OP-EQ OP? and if
      plan y a fa b fb +CASED-EQUAL if exit then
      plan y b fb a fa +CASED-EQUAL if exit then
   then
   ordered c TEXTUAL = and {: text:bool :}
   plan s" (" SQL+ plan c y a fa b ordered COMPARED+
   text if plan s\"  COLLATE \"C\"" SQL+ then
   plan s"  " SQL+ plan op SQL+ plan s"  " SQL+
   plan c y b fb a ordered COMPARED+
   plan s" )" SQL+ ;

: +TERM-EQUAL ( ^plan n ^form -- bool )
   {: plan node:n f:^ :} plan TREE {: state :}
   state node NODE-A@ {: a:n :} state node NODE-B@ {: b:n :}
   state a NODE-K N-IRI <> state b NODE-K N-IRI <> and
   if false exit then
   plan s" (" SQL+ plan a f 0 ARG-FORM TERM-OF+
   state node OP-NE OP?
   if plan s"  <> " SQL+ else plan s"  = " SQL+ then
   plan b f 1 ARG-FORM TERM-OF+ plan s" )" SQL+ true ;

: EQUAL+ ( ^plan n ^form -- )
   {: plan node:n f:^ :} plan TREE {: state :}
   plan node f +DATATYPE-EQUAL if exit then
   plan node f PAIR-CLASS {: c:n :}
   \ IRIs of disjoint shapes are of one root's class or of none.
   c IRIS >= if
      plan node f DISJOINT-PAIR+ if exit then
      state node OP-EQ OP? if
         plan node state node NODE-A@ f 0 ARG-FORM
         state node NODE-B@ f 1 ARG-FORM SAME-IRIS+ exit
      then
   then
   c 0<> if
      state node OP-NE OP? if s" <>" else s" =" then {: op:str :}
      plan node f c op false NATIVE-PAIR+ exit
   then
   plan node f DISJOINT-PAIR+ if exit then
   plan node KEYED-UNEQUAL+ if exit then
   plan node state node NODE-A@ state node NODE-B@
   state node OP-NE OP? +IRI-EQUAL if exit then
   plan node f +TERM-EQUAL if exit then
   plan node OP-NE NEGATED+ {: negated:bool :}
   plan s" sparql.equal(" SQL+ plan node f OPERANDS+
   negated if plan s" )" SQL+ then ;

: ORDERED+ ( ^plan n ^form -- )
   {: plan node:n f:^ :}
   plan node f PAIR-CLASS {: c:n :}
   c 0<> if
      plan node f c plan TREE node TEXT$ true NATIVE-PAIR+ exit
   then
   plan s" sparql.relation('" SQL+
   plan TREE node NODE-OP@ {: op:n :}
   op OP-LT = if plan s" <" SQL+ then
   op OP-LE = if plan s" <=" SQL+ then
   op OP-GT = if plan s" >" SQL+ then
   op OP-GE = if plan s" >=" SQL+ then
   plan s" '," SQL+ plan node f OPERANDS+ ;

: ARITHMETIC? ( ^plan n -- bool )
   {: plan node:n :} plan TREE {: state :}
   state node NODE-K N-BINARY <> if false exit then
   state node NODE-OP@ OP-ADD OP-DIVIDE BETWEEN? ;

\ Whether the node heads a left run of three or more arithmetic operators.
: CHAIN? ( ^plan n -- bool )
   {: plan node:n :} plan TREE node NODE-A@ {: a:n :}
   plan a ARITHMETIC? 0= if false exit then
   plan plan TREE a NODE-A@ ARITHMETIC? ;

\ The run's operators from the deepest, comma-separated.
: CHAIN-OPS+ ( ^plan n -- )
   {: plan node:n :} plan TREE {: state :}
   state node NODE-A@ {: a:n :}
   plan a ARITHMETIC? if plan a RECURSE plan s" ," SQL+ then
   state node NODE-OP@ {: op:n :}
   op OP-ADD = if plan s" +" SQL+ then
   op OP-SUBTRACT = if plan s" -" SQL+ then
   op OP-MULTIPLY = if plan s" *" SQL+ then
   op OP-DIVIDE = if plan s" /" SQL+ then ;

\ The run's deepest left operand, then each operator's right one,
\ comma-separated, each of the form the nested calls give it.
: CHAIN-TERMS+ ( ^plan n ^form -- )
   {: plan node:n f:^ :} plan TREE {: state :}
   state node NODE-A@ {: a:n :} f 0 ARG-FORM {: fa:^ :}
   plan a ARITHMETIC? if plan a fa RECURSE else plan a fa TERM-OF+ then
   plan s" ," SQL+ plan state node NODE-B@ f 1 ARG-FORM TERM-OF+ ;

: BINARY-TEST+ ( ^plan n ^form -- )
   {: plan node:n f:^ :}
   plan TREE node NODE-OP@ {: op:n :}
   op OP-OR OP-AND BETWEEN? if plan node f NULLABLE:SOME LOGICAL+ exit then
   op OP-IN OP-NOT-IN BETWEEN? if plan node f IN+ exit then
   op OP-EQ OP-NE BETWEEN? if plan node f EQUAL+ exit then
   plan node f ORDERED+ ;

: BINARY-TERM+ ( ^plan n ^form -- )
   {: plan node:n f:^ :}
   plan node CHAIN? if
      plan s" sparql.arithmetic_chain('{" SQL+ plan node CHAIN-OPS+
      plan s" }'::text[],ARRAY[" SQL+ plan node f CHAIN-TERMS+
      plan s" ]::jsonb[])" SQL+ exit
   then
   plan s" sparql.arithmetic(" SQL+
   plan plan TREE node TEXT$ STRING+ plan s" ," SQL+
   plan node f OPERANDS+ ;

: NOT+ ( ^plan n ^form -- )
   {: plan node:n f:^ :}
   plan s" (NOT " SQL+ plan plan TREE node NODE-A@ f 0 ARG-FORM TEST-OF+
   plan s" )" SQL+ ;

: SIGN+ ( ^plan n ^form -- )
   {: plan node:n f:^ :}
   plan s" sparql.arithmetic(" SQL+
   plan TREE node OP-POSITIVE OP?
   if plan s" 'u+'," SQL+ else plan s" 'u-'," SQL+ then
   plan s" NULL::jsonb," SQL+
   plan plan TREE node NODE-A@ f 0 ARG-FORM TERM-OF+ plan s" )" SQL+ ;

: COMPARISON? ( ^plan n -- bool )
   {: plan e:n :}
   plan TREE e NODE-OP@ {: op:n :} op OP-EQ OP-GE BETWEEN? ;

\ Whether e is a call or operator SQL NULL wherever an argument is: IN and
\ NOT IN only on the left and with a list, as sparql.in of none is false.
: USE? ( ^plan n -- bool )
   {: plan e:n :} plan TREE {: state :}
   state e NODE-K {: k:n :} state e NODE-OP@ {: op:n :}
   k N-CALL = if
      op OP-SAMETERM OP-ISNUMERIC BETWEEN?
      op OP-DATATYPE = or op OP-LANG = or op OP-STR = or
      op OP-CONTAINS OP-STRENDS BETWEEN? or
      op OP-UCASE OP-LCASE BETWEEN? or op OP-CONCAT = or exit
   then
   k N-BINARY <> if false exit then
   op OP-IN OP-NOT-IN BETWEEN? if state e NODE-B@ 0<> exit then
   plan e COMPARISON? ;

\ Whether a spread splits at USE? node e: only these writers read a variable
\ operand natively, STR only into a STRING-ROOT; any other writes the same
\ text with a column or its term.
: SPLIT-AT? ( ^plan n -- bool )
   {: plan e:n :} plan TREE {: state :}
   plan e USE? 0= if false exit then
   state e NODE-K N-CALL <> if true exit then
   state e NODE-OP@ {: op:n :}
   op OP-SAMETERM OP-ISNUMERIC BETWEEN?
   op OP-DATATYPE = or op OP-LANG = or
   op OP-CONTAINS OP-STRENDS BETWEEN? or
   op OP-STR = plan STRING-ROOT 0< 0= and or ;

\ v, the variable found so far (-1 none, -2 several), after finding w.
: ONE-OF ( n n -- n )
   {: v:n w:n :}
   w -1 = v w = or if v exit then
   v -1 = if w else -2 then ;

\ Copies to list the scope's binding of each variable but var that e
\ reads, once each.
: +READ-BINDINGS ( ^plan n n ^VEC:vector<binding> -- )
   {: plan e:n var:n list:^ :} plan TREE {: state :}
   e 0= if exit then
   state e VARIABLE? if
      plan e VAR {: k:n :}
      k var = list k FIND-VAR -1 > or if exit then
      plan plan PLAN-SCOPE @ k LOOKUP MATCH nullable
         none OF ENDOF
         some OF list COPY-BINDING ENDOF
      ;MATCH exit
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
   bs l LAYER-BINDINGS ! NULLABLE:NONE l LAYER-UNDER ! l ;

\ An arm's value in the work arena: sql of the shape, a column or not.
: ARM-VALUE ( ^plan n ^rel bool -- ^binding )
   {: plan shape:n sql:^ column:bool :}
   plan WORK-AL [type] binding ALLOC:NEW {: x:^ :}
   x -1 shape sql s" " SET-BINDING column x BINDING-COLUMN! x ;

\ l's last binding becomes arm value x.
: SET-ARM ( ^layer ^binding -- )
   {: l:^ x:^ :} l LAYER-BINDINGS @ LAST {: c:^ :}
   c BINDING-VAR @ x @ c ! >U32 c BINDING-VAR ! ;

\ Whether b is a column PostgreSQL reads without computing: no spread's term
\ and no column of a subquery it may pull up, which copies its expression.
: STORED? ( ^binding -- bool )
   {: b:^ :}
   b BINDING-COLUMN? b BINDING-SPREAD @ NULLABLE:SOME? 0= and
   b BINDING-SQL @ COPIES 0= and ;

\ e's form in scope l after SET-ARM. Of that binding a form reads only the
\ shape and whether it is STORED?, so it serves any arm alike in both.
: ARM-FORM ( ^plan n ^layer ^binding -- ^form )
   {: plan e:n l:^ x:^ :} l x SET-ARM
   plan PLAN-SCOPE @ {: scope :}
   l NULLABLE:SOME plan PLAN-SCOPE ! plan e FORM-OF scope plan PLAN-SCOPE ! ;

\ e written by q with form f in scope l after SET-ARM.
: ARM+ ( ^plan n ^form [ ^plan n ^form -- ] ^layer ^binding -- )
   {: plan e:n f:^ q l:^ x:^ :} l x SET-ARM
   plan PLAN-SCOPE @ {: scope :}
   l NULLABLE:SOME plan PLAN-SCOPE !
   plan e f q execute scope plan PLAN-SCOPE ! ;

\ ARM+'s text, in a new rel.
: ARM-SQL ( ^plan n ^form [ ^plan n ^form -- ] ^layer ^binding -- ^rel )
   {: plan e:n f:^ q l:^ x:^ :}
   plan PLAN-OUT @ {: out:^ :} plan NEW-SQL {: v:^ :}
   v plan PLAN-OUT ! plan e f q l x ARM+ out plan PLAN-OUT ! v ;

\ e's arm over x, the parameter and texted counts right after it, and whether
\ e, written by q, reads x, of a shape, natively: f is e's form over x, g over
\ a term.
: NATIVE? ( ^plan n ^form ^form [ ^plan n ^form -- ] ^layer ^binding
      -- ^rel n n bool )
   {: plan e:n f:^ g:^ q l:^ x:^ :}
   plan e f q l x ARM-SQL {: a:^ :}
   a plan PLAN-ARGUMENTS @ SEG-COUNT plan PLAN-TEXTED @ SEG-COUNT
   plan NEW-SQL {: t:^ :} plan t x +TERM
   plan PLAN-CURSORS @ a
   plan e g q l plan GENERIC t false ARM-VALUE ARM-SQL REL= 0= ;

\ Stores NATIVE? at flag and answers e's arm over x, in the work arena; the
\ trial keeps the arm's parameters where it is native. The trial compiles no
\ group or source: NODE-FORM never splits a node over an EXISTS.
: MARK-NATIVE ( ^plan n ^form ^form [ ^plan n ^form -- ] ^layer ^binding
      ^bool -- ^rel )
   {: plan e:n f:^ g:^ q l:^ x:^ flag:^ :}
   plan plan WORK-AL NEW-TRANSIENT
   [: plan [: plan e f g q l x NATIVE? ;] IN-TRIAL flag ! ;] IN-TEXTS-REL ;

: ANY-SET? ( ^VEC:vector<bool> -- bool )
   {: flags:^ :}
   flags VEC:COUNT 0 ?do
      flags i VEC:AT @ if true unloop exit then
   loop false ;

\ Appends `c IS NULL AND ` of each column whose flag is set.
: +NONE-SET ( ^plan ^spread ^VEC:vector<bool> -- )
   {: plan sp:^ natives:^ :}
   sp PART-COUNT 0 ?do
      natives i VEC:AT @ if
         plan plan PLAN-OUT @ sp i PART-AT sp SPREAD-ALIAS @ +PART-UNDER
         plan s"  IS NULL AND " SQL+
      then
   loop ;

\ Opens column k's arm after those flagged: `(CASE WHEN `, then ` WHEN `;
\ held, `((`, then ` OR (`, and a guarded column's guard.
: ARM-OPEN+ ( ^plan ^spread n bool bool -- )
   {: plan sp:^ k:n later:bool held:bool :}
   held if
      plan later if s"  OR (" else s" ((" then SQL+
      plan plan PLAN-OUT @ sp k PART-AT sp SPREAD-ALIAS @ +PART-GUARD exit
   then plan later if s"  WHEN " else s" (CASE WHEN " then SQL+ ;

\ Where e reads part k of sp, b's spread, natively, sets its flag and
\ appends its arm, its test and e over it, held, on its bare column; never
\ a term part.
: COLUMN-ARM+ ( ^plan n ^form [ ^plan n ^form -- ] ^layer ^binding ^spread n
      ^VEC:vector<bool> bool -- )
   {: plan e:n g:^ q l:^ b:^ sp:^ k:n natives:^ held:bool :}
   sp k PART-AT SPREAD-PART-SHAPE @ {: shape:n :}
   shape 0< if exit then
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan plan WORK-AL NEW-TRANSIENT
   [: plan sp k held if BARE-SPREAD-PART else SPREAD-PART then nip ;]
   IN-TEXTS-REL {: v:^ :}
   plan shape v b BINDING-COLUMN? ARM-VALUE {: x:^ :}
   plan e l x ARM-FORM {: f:^ :}
   natives ANY-SET? {: later:bool :} natives k VEC:AT {: flag:^ :}
   plan e f g q l x flag MARK-NATIVE {: arm:^ :}
   flag @ if
      plan sp k later held ARM-OPEN+
      plan PLAN-OUT @ v +REL plan s"  IS NOT NULL" SQL+
      plan held if s"  AND " else s"  THEN " then SQL+
      plan PLAN-OUT @ arm +REL held if plan s" )" SQL+ then
   then work mark ARENA:CUT ;

\ Whether the spread ends in a term part, the only one not flagged.
: TERM-ALONE? ( ^spread ^VEC:vector<bool> -- bool )
   {: sp:^ natives:^ :}
   sp PART-COUNT 1- 0 ?do
      natives i VEC:AT @ 0= if false unloop exit then
   loop sp TERM-PART? ;

\ The arm of e over the terms of sp's unflagged parts, sp b's spread, none
\ where all are flagged; g is its form but over a lone term part that is
\ STORED?.
: REST-ARM+ ( ^plan n ^form [ ^plan n ^form -- ] ^layer ^binding ^spread
      ^VEC:vector<bool> bool -- )
   {: plan e:n g:^ q l:^ b:^ sp:^ natives:^ held:bool :}
   plan plan WORK-AL NEW-TRANSIENT
   [: plan sp [: natives swap VEC:AT @ 0= ;] TERM-COLUMNS ;]
   IN-TEXTS-REL {: rest:^ :}
   rest EMPTY? if exit then
   held if plan s"  OR (" SQL+ plan sp natives +NONE-SET
   else plan s"  ELSE " SQL+ then
   plan GENERIC rest b BINDING-COLUMN? sp natives TERM-ALONE? and ARM-VALUE
   {: x:^ :}
   x STORED? if plan e l x ARM-FORM else g then {: f:^ :}
   plan e f q l x ARM+
   held if plan s" )" SQL+ then ;

\ e, of form f, written by q with an arm per column of b's spread it reads
\ natively, as q writes it where there is none; held, e a test in a
\ condition, its arms are ORed: equal where false and NULL drop a row alike.
\ What an arm reads is copied into the statement, so the cuts may drop it.
: SPREAD+ ( ^plan n ^form ^binding [ ^plan n ^form -- ] bool -- )
   {: plan e:n f:^ b:^ q held:bool :}
   \ A binding with no spread has nothing to split: e is written whole.
   b BINDING-SPREAD @ MATCH nullable
      none OF plan e f q execute exit ENDOF
      some OF ENDOF
   ;MATCH {: sp:^ :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan e b ARM-LAYER {: l:^ :}
   plan WORK-AL sp PART-COUNT [type] bool VEC:NEW-N {: natives:^ :}
   plan e l plan GENERIC b BINDING-SQL @ false ARM-VALUE ARM-FORM {: g:^ :}
   sp PART-COUNT 0 ?do plan e g q l b sp i natives held COLUMN-ARM+ loop
   natives ANY-SET? if
      plan e g q l b sp natives held REST-ARM+
      plan held if s" )" else s"  END)" then SQL+
   else plan e f q execute then
   work mark ARENA:CUT ;

: BOOLEAN-CALL? ( ^plan n -- bool )
   {: plan call:n :}
   plan TREE call EXISTS-CALL? if true exit then
   plan TREE call NODE-OP@ {: op:n :}
   op OP-LANGMATCHES = op OP-BOUND = or
   op OP-CONTAINS OP-STRENDS BETWEEN? or
   op OP-SAMETERM OP-REGEX BETWEEN? or ;

: BOOLEAN? ( ^plan n -- bool )
   {: plan node:n :}
   plan TREE node NODE-K case
      N-UNARY of plan TREE node OP-NOT OP? exit endof
      N-BINARY of plan node ARITHMETIC? 0= exit endof
      N-CALL of plan node BOOLEAN-CALL? exit endof
   endcase false ;

: NUMBER-ROOT ( ^plan -- n ) [: NUMBERS? ;] ROOT-OF ;

: BOOLEAN-ROOT ( ^plan -- n ) [: BOOLEANS? ;] ROOT-OF ;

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

\ A form of shape x that reads no spread, in the work arena.
: BLANK-FORM ( ^plan n -- ^form )
   {: plan x:n :}
   plan WORK-AL [type] form ALLOC:NEW {: f:^ :}
   x f FORM-SHAPE! NULLABLE:NONE f FORM-ROOTS ! NO-ROOT f FORM-HELD!
   f FORM-UNFLAGGED! 0 f FORM-CHOSEN c! 0 f FORM-TEXT!
   -1 f FORM-SPREAD! NULLABLE:NONE f FORM-ARGS ! f ;

: ROOT-HOLDS? ( ^plan ^known-term -- bool )
   {: plan term:^ :} plan [: term HOLDS? ;] ROOT-OF 0< 0= ;

\ A native string value is native text.
: +NATIVE-TEXT ( ^plan ^form -- )
   {: plan f:^ :}
   f FORM-SHAPE@ {: x:n :}
   x 0< f FORM-TEXT@ 0<> or if exit then
   plan x STRINGS? if 1 f FORM-TEXT! then ;

: VAR-FORM ( ^plan n -- ^form )
   {: plan e:n :}
   plan plan PLAN-SCOPE @ plan e VAR LOOKUP MATCH nullable
      none OF
         plan GENERIC BLANK-FORM {: u:^ :}
         true u FORM-UNBOUND! true u FORM-ATOMIC! u exit
      ENDOF
      some OF ENDOF
   ;MATCH {: b:^ :}
   plan b BINDING-SHAPE @ BLANK-FORM {: f:^ :}
   true f FORM-ATOMIC! plan f +NATIVE-TEXT
   b BINDING-SHAPE @ KNOWN = if
      plan plan b BINDING-TERM @ TEXT-KNOWN ROOT-HOLDS? if
         SOME-ROOT f FORM-HELD!
      then
   then
   b BINDING-SPREAD @ MATCH nullable
      none OF f exit ENDOF
      some OF ENDOF
   ;MATCH {: sp:^ :}
   plan WORK-AL sp PART-COUNT [type] n VEC:NEW-N {: rs:^ :}
   sp PART-COUNT 0 ?do
      sp i PART-AT SPREAD-PART-SHAPE @ rs i VEC:AT !
   loop
   rs NULLABLE:SOME f FORM-ROOTS ! plan e VAR f FORM-SPREAD!
   true f FORM-NULLS! f ;

\ A constant's form: KNOWN, held in the root that keeps its exact term.
: CONSTANT-FORM ( ^plan n -- ^form )
   {: plan e:n :}
   plan KNOWN BLANK-FORM {: f:^ :} true f FORM-ATOMIC!
   plan e NODE-KNOWN {: term:^ :}
   plan TREE e NODE-K N-LITERAL = if
      plan e DATATYPE-CLASS TEXTUAL = if
         1 f FORM-TEXT!
      then
   then
   plan [: term KEEPS? ;] ROOT-OF f FORM-HELD!
   f FORM-HELD@ 0< if
      plan term ROOT-HOLDS? if SOME-ROOT f FORM-HELD! then
   then f ;

\ Whether a and b are forms of constants alike.
: SAME-CONSTANT? ( ^form ^form -- bool )
   {: a:^ b:^ :}
   a FORM-ATOMIC? b FORM-ATOMIC? and 0= if false exit then
   a FORM-SHAPE@ KNOWN = b FORM-SHAPE@ KNOWN = and 0= if false exit then
   a FORM-HELD@ b FORM-HELD@ = a FORM-TEXT@ b FORM-TEXT@ = and ;

\ Node e's form into fs at i, the forms starting at index at; a
\ constant's alike the one before it is that one.
: +FORM-AT ( ^plan n ^VEC:vector<nullable<form>> n n -- )
   {: plan e:n fs:^ i:n at:n :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan e FORM-OF {: fa:^ :} fa NULLABLE:SOME fs i VEC:AT !
   i at > if
      fs i 1- VEC:AT @ MATCH nullable none OF exit ENDOF some OF ENDOF ;MATCH
      {: prev:^ :}
      prev fa SAME-CONSTANT? if
         work mark ARENA:CUT prev NULLABLE:SOME fs i VEC:AT !
      then
   then ;

\ The forms of the list's expressions, into fs from index at.
: +LIST-FORMS ( ^plan n ^VEC:vector<nullable<form>> n -- )
   {: plan list:n fs:^ at:n :} plan TREE {: state :}
   at list begin dup 0<> while
      {: i:n each:n :}
      plan state each NODE-A@ fs i at +FORM-AT
      i 1+ state each NODE-B@
   repeat 2drop ;

\ The COALESCE call's argument forms into fs from index at, each SPLICED?
\ one's in its place; the index after them.
: +SPLICED-FORMS ( ^plan n ^VEC:vector<nullable<form>> n -- n )
   {: plan call:n fs:^ at:n :} plan TREE {: state :}
   at state call NODE-A@ begin dup 0<> while
      {: i:n list:n :} state list NODE-A@ {: arg:n :}
      state arg SPLICED? if plan arg fs i RECURSE
      else plan arg fs i 0 +FORM-AT i 1+ then
      state list NODE-B@
   repeat drop ;

\ A call's arguments' forms, or an IN's left operand's and then its list's;
\ NULL-PTR for EXISTS or an aggregate.
: ARG-FORMS ( ^plan n -- ^VEC:vector<nullable<form>> )
   {: plan e:n :} plan TREE {: state :}
   state e NODE-K N-CALL = if
      state e EXISTS-CALL? state e AGGREGATE? or if NULL-PTR exit then
      state e OP-COALESCE OP? if
         plan WORK-AL state e SPLICED-COUNT [type] nullable<form> VEC:NEW-N
         {: fs:^ :} plan e fs 0 +SPLICED-FORMS drop fs exit
      then
      plan WORK-AL state e NODE-A@ state swap LIST-LENGTH
      [type] nullable<form> VEC:NEW-N {: fs:^ :}
      plan state e NODE-A@ fs 0 +LIST-FORMS fs exit
   then
   state e NODE-B@ {: list:n :}
   plan WORK-AL state list LIST-LENGTH 1+ [type] nullable<form> VEC:NEW-N
   {: fs:^ :} plan state e NODE-A@ FORM-OF NULLABLE:SOME fs 0 VEC:AT !
   plan list fs 1 +LIST-FORMS fs ;

\ Whether e's operand forms are a vector: a call's or an IN's.
: VECTOR-ARGS? ( ^plan n -- bool )
   {: plan e:n :}
   plan TREE e NODE-K N-CALL = if true exit then
   plan TREE e NODE-K N-BINARY = 0= if false exit then
   plan TREE e NODE-OP@ {: op:n :} op OP-IN OP-NOT-IN BETWEEN? ;

\ f, e's form in the work arena, holding its operands': an operator's
\ are decided before f is made, so a deep nest of them holds nothing on
\ the way down.
: OPERANDS-FORM ( ^plan n -- ^form )
   {: plan e:n :} plan TREE {: state :}
   plan e VECTOR-ARGS? if
      plan e ARG-FORMS {: fs:^ :}
      plan GENERIC BLANK-FORM {: f:^ :} fs NULLABLE:SOME f FORM-ARGS ! f exit
   then
   plan state e NODE-A@ FORM-OF {: fa:^ :}
   state e NODE-K N-BINARY = if
      plan state e NODE-B@ FORM-OF {: fb:^ :}
      plan GENERIC BLANK-FORM {: f:^ :}
      plan WORK-AL 2 [type] nullable<form> VEC:NEW {: fs:^ :}
      fa NULLABLE:SOME fs 0 VEC:AT ! fb NULLABLE:SOME fs 1 VEC:AT !
      fs NULLABLE:SOME f FORM-ARGS ! f exit
   then
   plan GENERIC BLANK-FORM {: f:^ :}
   plan WORK-AL 1 [type] nullable<form> VEC:NEW {: fs:^ :}
   fa NULLABLE:SOME fs 0 VEC:AT ! fs NULLABLE:SOME f FORM-ARGS ! f ;

\ Whether USE? node e is SQL NULL wherever its spread's variable is
\ unbound: IN and NOT IN by their left operand alone.
: ARGS-NULL? ( ^plan n ^form -- bool )
   {: plan e:n f:^ :}
   plan e USE? 0= if false exit then
   plan TREE e NODE-OP@ {: op:n :}
   op OP-IN OP-NOT-IN BETWEEN? if f 0 ARG-FORM FORM-NULLS? exit then
   f ARG-COUNT 0 ?do
      f i ARG-FORM FORM-NULLS? if true unloop exit then
   loop false ;

\ Whether f states no more than that it is GENERIC and which spread it
\ reads.
: DEFAULT? ( ^form -- bool )
   {: f:^ :}
   f FORM-SHAPE@ 0< f FORM-ROOTS @ NULLABLE:SOME? 0= and
   f FORM-UNBOUND? 0= and f FORM-CHOSEN c@ 0= and f FORM-TEXT@ 0= and
   f FORM-TEST? 0= and f FORM-NULLS? 0= and ;

\ Whether an operand's term is written the same by a DEFAULT? form holding
\ no operand forms as by its own, fa: a variable's or a constant's, or such
\ a form itself.
: TERM-PLAIN? ( ^form -- bool )
   {: fa:^ :}
   fa FORM-ATOMIC? if true exit then
   fa DEFAULT? 0= if false exit then
   fa ARG-COUNT 0= ;

\ Whether f, holding operand forms, needs none of them: it is DEFAULT? and
\ each operand TERM-PLAIN?, so every writer writes its operands' terms
\ alike by f.
: ALL-PLAIN? ( ^form -- bool )
   {: f:^ :}
   f ARG-COUNT {: count:n :}
   count 0= if false exit then
   f DEFAULT? 0= if false exit then
   count 0 ?do
      f i ARG-FORM TERM-PLAIN? 0= if false unloop exit then
   loop true ;

: +UNITED-PART ( ^plan ^VEC:vector<n> n -- )
   {: plan parts:^ x:n :}
   parts plan x ROOT VEC:AT {: at:^ :}
   at @ 0< if x else plan at @ x UNITED then at ! ;

\ Adds choice c's shapes to parts, by root; answers 1 where c is a known
\ term no root holds, else 2 where c may be a term no part of c keeps, else 0.
: +CHOICE-PARTS ( ^plan ^VEC:vector<n> ^form -- n )
   {: plan parts:^ c:^ :}
   c FORM-UNBOUND? if 0 exit then
   c FORM-ROOTS @ MATCH nullable
      none OF ENDOF
      some OF {: rs:^ :}
         0 rs VEC:COUNT 0 ?do
            rs i VEC:AT @ {: x:n :}
            x 0< if drop 2 else plan parts x +UNITED-PART then
         loop exit
      ENDOF
   ;MATCH
   c FORM-SHAPE@ {: x:n :}
   x 0< 0= if plan parts x +UNITED-PART 0 exit then
   x KNOWN <> if 2 exit then
   c FORM-HELD@ {: h:n :}
   h 0< if h SOME-ROOT = if 2 else 1 then exit then
   plan parts h +UNITED-PART 0 ;

\ Whether a COALESCE argument before its last is a computed spread, one
\ not a variable's: that COALESCE coalesces its arguments' terms.
: SPREAD-TESTED? ( ^plan n ^form -- bool )
   {: plan e:n f:^ :}
   plan TREE e OP-COALESCE OP? 0= if false exit then
   plan e CHOICES {: limit:n start:n :}
   limit 1- start ?do
      f i ARG-FORM {: c:^ :}
      c FORM-ROOTS @ NULLABLE:SOME?
      c FORM-ATOMIC? 0= and if
         true unloop exit
      then
   loop false ;

: CHOICE-FORM ( ^plan n ^form -- )
   {: plan e:n f:^ :}
   plan TREE e VOLATILE? if exit then
   plan e f SPREAD-TESTED? if exit then
   plan PLAN-STORE @ STORE-SHAPES @ VEC:COUNT {: count:n :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   \ Nothing allocates above parts: an exit that keeps no roots cuts it.
   plan WORK-AL count 1+ [type] n VEC:NEW-N {: parts:^ :}
   count 0 ?do -1 parts i VEC:AT ! loop
   0 plan e CHOICES ?do plan parts f i ARG-FORM +CHOICE-PARTS max loop
   {: kind:n :}
   0 count 0 ?do parts i VEC:AT @ 0< 0= if 1+ then loop {: found:n :}
   found 0= if kind 0= f FORM-UNBOUND! work mark ARENA:CUT exit then
   kind 2 = if work mark ARENA:CUT exit then
   kind 0<> {: term:bool :}
   found 1 = term 0= and if
      count 0 ?do
         parts i VEC:AT @ dup 0< if drop else f FORM-SHAPE! then
      loop work mark ARENA:CUT exit
   then
   f FORM-SPREAD@ -2 = if work mark ARENA:CUT exit then
   0 count 0 ?do
      parts i VEC:AT @ dup 0< if drop else over parts swap VEC:AT ! 1+ then
   loop
   term if GENERIC over parts swap VEC:AT ! 1+ then
   parts swap VEC:RESIZE-N parts NULLABLE:SOME f FORM-ROOTS ! ;

\ Whether e can raise nothing and runs no subquery in a size: an error but
\ a built text's or a REGEX's is NULL, and no size runs an EXISTS e calls.
: QUIET? ( ^plan n -- bool )
   {: plan top:n :} plan TREE {: state :}
   top begin dup 0<> while
      {: e:n :}
      state e VARIABLE? if
         plan plan PLAN-SCOPE @ plan e VAR LOOKUP MATCH nullable
            none OF true ENDOF
            some OF {: b:^ :} b BINDING-SHAPE @ KNOWN = b STORED? or ENDOF
         ;MATCH exit
      then
      state e CONSTANT? if true exit then
      state e NODE-K N-CALL = if state e EXISTS-CALL? if true exit then then
      state e BUILT? state e OP-REGEX OP? or if false exit then
      state e NODE-PARTS {: one:n two:n three:n next:n :}
      plan one RECURSE 0= if false exit then
      plan two RECURSE 0= if false exit then
      plan three RECURSE 0= if false exit then
      next
   repeat drop true ;

\ Whether the sizes of text call e's arguments, forms from index at, and
\ an IF's test are QUIET?; the index after them.
: SIZES-QUIET? ( ^plan n ^form n -- n bool )
   {: plan e:n f:^ at:n :} plan TREE {: state :}
   at state e NODE-A@ begin dup 0<> while
      {: i:n list:n :} state list NODE-A@ {: arg:n :}
      state e OP-COALESCE OP? state arg SPLICED? and if plan arg f i RECURSE
      else
         f i ARG-FORM {: c:^ :} i 1+
         c FORM-TEXT@ 2 < state e OP-IF OP? i 0= and or if plan arg QUIET?
         else state arg OP-COALESCE OP? if true
         else plan arg c 0 RECURSE nip then then
      then 0= if false exit then
      state list NODE-B@
   repeat drop true ;

\ Whether IF e, its test not settled, has a BUILT? test or a NESTED? branch.
: IF-NESTED? ( ^plan n ^form -- bool )
   {: plan e:n f:^ :} plan TREE {: state :}
   f FORM-CHOSEN c@ 0<> if false exit then
   state state e 0 ARGUMENT@ BUILT? if true exit then
   plan state e 1 ARGUMENT@ f 1 ARG-FORM NESTED? if true exit then
   plan state e 2 ARGUMENT@ f 2 ARG-FORM NESTED? ;

: +HELD-TEXT ( ^plan n ^form -- )
   {: plan e:n f:^ :}
   f FORM-SHAPE@ {: x:n :}
   x 0< if exit then
   plan x STRINGS? 0= if exit then
   false plan e CHOICES ?do f i ARG-FORM FORM-TEXT@ 1 > or loop
   0= if exit then
   plan TREE e OP-COALESCE OP? if
      plan e f 0 SIZES-QUIET? nip 0= if exit then
   else
      plan e f IF-NESTED? if exit then
   then 3 f FORM-TEXT! ;

\ An IF whose settled test chooses branch k has its value.
: CHOSEN-FORM ( ^form u8 -- )
   {: f:^ k:u8 :} f k ARG-FORM {: c:^ :}
   k f FORM-CHOSEN c! c FORM-SHAPE@ f FORM-SHAPE!
   c FORM-ROOTS @ f FORM-ROOTS ! c FORM-HELD@ f FORM-HELD!
   c FORM-UNBOUND? f FORM-UNBOUND! ;

: ALL-TEXT? ( ^form -- bool )
   {: f:^ :}
   f ARG-COUNT 0 ?do
      f i ARG-FORM FORM-TEXT@ 0= if false unloop exit then
   loop true ;

\ SUBSTR of a native string, its start at least 1 and its length integer
\ literals of an int4, is a value of its root.
: SUBSTR-FORM ( ^plan n ^form -- )
   {: plan e:n f:^ :} plan TREE {: state :}
   plan state e 1 ARGUMENT@ INT-LITERAL 1 < if exit then
   state e CALL-COUNT 3 = if
      plan state e 2 ARGUMENT@ INT-LITERAL 0< if exit then
   then
   f 0 ARG-FORM FORM-SHAPE@ {: x:n :}
   x 0< if exit then
   plan x STRINGS? if plan x ROOT f FORM-SHAPE! then ;

: CAST-FORM ( ^plan ^form -- )
   {: plan f:^ :}
   f 0 ARG-FORM FORM-SHAPE@ {: x:n :}
   x 0< if exit then
   plan x STRINGS? plan x NUMBERS? or if plan NUMBER-ROOT f FORM-SHAPE! then ;

\ The shape and text of a call other than EXISTS or an aggregate.
: CALL-FORM ( ^plan n ^form -- )
   {: plan e:n f:^ :} plan TREE {: state :}
   state e NODE-OP@ {: op:n :}
   op OP-COALESCE OP-IF BETWEEN? if
      plan e f STATIC-CHOICE {: k:n :}
      k 0<> if f k >U8 CHOSEN-FORM else plan e f CHOICE-FORM then
      plan e f +HELD-TEXT exit
   then
   op OP-STR = if
      f 0 ARG-FORM {: a:^ :}
      a FORM-ROOTS @ NULLABLE:SOME? plan a FORM-SHAPE@ NO-BLANKS? or if
         a FORM-TEXT@ 1 > if 3 else 1 then f FORM-TEXT!
         plan STRING-ROOT f FORM-SHAPE!
      then exit
   then
   op OP-UCASE OP-LCASE BETWEEN? op OP-CONCAT = or if
      f ALL-TEXT? if 2 f FORM-TEXT! plan STRING-ROOT f FORM-SHAPE! then
      exit
   then
   op OP-SUBSTR = if plan e f SUBSTR-FORM exit then
   state e INTEGER-CAST? if plan f CAST-FORM then ;

\ Arm e's form, none where e holds no `&&` or `||`, and its spread.
\ Forming leaves only forms in the work arena, so the cut frees nothing else.
: OPERAND-OF ( ^plan n -- nullable<form> n )
   {: plan e:n :} plan WORK-ARENA {: work:^ :}
   work ARENA:MARK {: mark:n :} plan e FORM-OF {: f:^ :}
   f FORM-SPREAD@ {: v:n :}
   plan e LOGICAL? if f FORM-ARGS @ NULLABLE:SOME?
   else f FORM-CONNECTIVE? then
   if f NULLABLE:SOME v exit then
   work mark ARENA:CUT NULLABLE:NONE v ;

\ The form of `&&` or `||` e, made after its arms' are decided and any cut,
\ so no cut frees it.
: LOGICAL-FORM ( ^plan n -- ^form )
   {: plan e:n :} plan TREE {: state :}
   plan state e NODE-A@ OPERAND-OF {: fa va:n :}
   plan state e NODE-B@ OPERAND-OF {: fb vb:n :}
   plan plan BOOLEAN-ROOT BLANK-FORM {: f:^ :}
   true f FORM-TEST! true f FORM-CONNECTIVE!
   va vb ONE-OF f FORM-SPREAD!
   fa NULLABLE:SOME? fb NULLABLE:SOME? or if
      plan WORK-AL 2 [type] nullable<form> VEC:NEW {: fs:^ :}
      fa fs 0 VEC:AT ! fb fs 1 VEC:AT ! fs NULLABLE:SOME f FORM-ARGS !
   then plan f +NATIVE-TEXT f ;

\ The expression's form in the scope, of its operands'; an ALL-PLAIN? one
\ is cut with theirs and stands for them, so a generic nest holds one form.
: NODE-FORM ( ^plan n -- ^form )
   {: plan e:n :} plan TREE {: state :}
   state e VARIABLE? if plan e VAR-FORM exit then
   state e CONSTANT? if plan e CONSTANT-FORM exit then
   plan e LOGICAL? if plan e LOGICAL-FORM exit then
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan e OPERANDS-FORM {: f:^ :}
   state e NODE-K N-CALL = f ARG-COUNT 0= and
   state e EXISTS-CALL? state e AGGREGATE? or and if
      -2 f FORM-SPREAD!
      state e AGGREGATE? if plan e AGGREGATE-SHAPE f FORM-SHAPE! then
   else
      -1 f ARG-COUNT 0 ?do f i ARG-FORM FORM-SPREAD@ ONE-OF loop
      f FORM-SPREAD!
      false f ARG-COUNT 0 ?do
         f i ARG-FORM FORM-CONNECTIVE? or
      loop if true f FORM-CONNECTIVE! then
      plan e f ARGS-NULL? f FORM-NULLS!
      state e NODE-K N-CALL = if plan e f CALL-FORM then
   then
   plan e BOOLEAN? if true f FORM-TEST! plan BOOLEAN-ROOT f FORM-SHAPE! then
   plan f +NATIVE-TEXT
   f ALL-PLAIN? 0= if f exit then
   f FORM-SPREAD@ {: spread:n :} work mark ARENA:CUT
   plan GENERIC BLANK-FORM spread over FORM-SPREAD! ;

\ The binding of the spread e splits on: at a SPLIT-AT? node, NULL
\ wherever the one variable with a spread it reads is unbound.
: SPLIT-OF ( ^plan n ^form -- nullable<binding> )
   {: plan e:n f:^ :}
   f FORM-NULLS? 0= if NULLABLE:NONE exit then
   f FORM-SPREAD@ {: v:n :}
   v 0< if NULLABLE:NONE exit then
   plan e SPLIT-AT? 0= if NULLABLE:NONE exit then
   plan plan PLAN-SCOPE @ v LOOKUP ;

: BOOLEAN-FORM+ ( ^plan n ^form -- )
   {: plan node:n f:^ :}
   plan TREE node NODE-K case
      N-UNARY of plan node f NOT+ endof
      N-BINARY of plan node f BINARY-TEST+ endof
      plan node f CALL-TEST+
   endcase ;

\ The boolean-valued expression as an SQL boolean.
: BOOLEAN+ ( ^plan n ^form -- )
   {: plan node:n f:^ :}
   plan node f SPLIT-OF MATCH nullable
      none OF ENDOF
      some OF {: b:^ :}
         plan node f b ['] BOOLEAN-FORM+ plan node CONDITION? SPREAD+ exit
      ENDOF
   ;MATCH plan node f BOOLEAN-FORM+ ;

\ The expression's effective boolean value; a native boolean binding's is
\ its column.
: TEST+ ( ^plan n ^form -- )
   {: plan node:n f:^ :}
   f FORM-TEST? if plan node f BOOLEAN+ exit then
   plan node BOOLEAN-VAR MATCH nullable
      none OF ENDOF
      some OF {: b:^ :} plan PLAN-OUT @ b +BINDING exit ENDOF
   ;MATCH
   plan s" sparql.ebv(" SQL+ plan node f TERM-OF+
   plan s" )" SQL+ ;

: TERM-FORM+ ( ^plan n ^form -- )
   {: plan node:n f:^ :}
   plan TREE node NODE-K case
      N-UNARY of plan node f SIGN+ endof
      N-BINARY of plan node f BINARY-TERM+ endof
      N-CALL of plan node f CALL-TERM+ endof
      \ N-VAR, N-IRI or N-LITERAL: the parser makes no other expression.
      plan node TERM+
   endcase ;

: GENERIC-TERM+ ( ^plan n ^form -- )
   {: plan node:n f:^ :}
   f FORM-TEST? if
      plan PLAN-OUT @ s" sparql.boolean" +OPEN-CALL plan node f BOOLEAN+
      plan s" )" SQL+ exit
   then
   plan node f TERM-FORM+ ;

: SUBSTR+ ( ^plan n ^form -- )
   {: plan e:n f:^ :} plan TREE {: state :}
   plan PLAN-OUT @ {: v:^ :}
   plan s" substring(" SQL+ plan state e 0 ARGUMENT@ f 0 ARG-FORM VALUE-OF+
   plan s"  FROM " SQL+ v plan state e 1 ARGUMENT@ INT-LITERAL +INT
   state e CALL-COUNT 3 = if
      plan s"  FOR " SQL+ v plan state e 2 ARGUMENT@ INT-LITERAL +INT
   then plan s" )" SQL+ ;

: INTEGER+ ( ^plan n ^form -- )
   {: plan e:n f:^ :} f 0 ARG-FORM {: fa:^ :}
   plan fa FORM-SHAPE@ NUMBERS?
   if plan s" trunc(" SQL+
   else plan PLAN-OUT @ s" sparql.text_integer" +OPEN-CALL then
   plan plan TREE e 0 ARGUMENT@ fa VALUE-OF+ plan s" )" SQL+ ;

\ b, a constant's binding, becomes its value in root h, whose `in` keeps
\ its term.
: KEEP-HELD ( ^plan ^binding n -- )
   {: plan b:^ h:n :}
   plan NEW-SQL {: v:^ :}
   v plan h SHAPE@ SHAPE-IN @ b +CALL-OF
   b -1 h v s" " SET-BINDING ;

\ b becomes choice e of form f's value, a held constant's in its root.
: SET-CHOICE ( ^plan n ^form ^binding -- )
   {: plan e:n f:^ b:^ :}
   plan e f b VALUE-AT f FORM-HELD@ {: h:n :}
   h 0< 0= if plan b h KEEP-HELD then ;

: CHOICE-VALUE ( ^plan n ^form n ^VEC:vector<binding> -- )
   {: plan arg:n f:^ i:n bs:^ :}
   bs VEC:PUSH {: b:^ :} plan arg f i ARG-FORM b SET-CHOICE ;

\ q runs on each bound COALESCE argument from index at, a SPLICED? one's own
\ in place, with its index and whether one came before; the index after, that.
: EACH-BOUND ( ^plan n ^form [ n n bool -- ] n bool -- n bool )
   {: plan call:n f:^ q at:n any:bool :} plan TREE {: state :}
   at any state call NODE-A@ begin dup 0<> while
      {: i:n done:bool list:n :} state list NODE-A@ {: arg:n :}
      state arg SPLICED? if plan arg f q i done RECURSE
      else
         f i ARG-FORM FORM-UNBOUND? if done
         else arg i done q execute true then
         i 1+ swap
      then
      state list NODE-B@
   repeat drop ;

\ IF's branch values, both, as +IF-ROOT reads them by place; COALESCE's
\ argument values, an unbound one's none.
: CHOICE-VALUES ( ^plan n ^form -- ^VEC:vector<binding> )
   {: plan e:n f:^ :} plan TREE {: state :}
   plan e CHOICES {: limit:n start:n :}
   plan AL 0 [type] binding VEC:NEW {: bs:^ :}
   bs limit start - VEC:RESERVE-N
   state e OP-COALESCE OP? if
      plan e f [: drop plan -rot f swap bs CHOICE-VALUE ;] 0 false
      EACH-BOUND 2drop bs exit
   then
   limit start ?do
      plan state e i ARGUMENT@ f i bs CHOICE-VALUE
   loop bs ;

\ b's value in root r, NULL where it has none there; r GENERIC for a
\ term part, a term binding's or a spread's term part's.
: +ROOT-VALUE ( ^plan ^binding n -- )
   {: plan b:^ r:n :}
   b BINDING-SPREAD @ MATCH nullable
      none OF ENDOF
      some OF {: sp:^ :}
         r 0< if
            sp TERM-PART? if
               plan plan PLAN-OUT @ sp LAST-PART sp SPREAD-ALIAS @
               +PART-UNDER
            else plan s" NULL::jsonb" SQL+ then exit
         then
         plan r sp ROOT-COLUMNS {: v:^ :}
         v EMPTY? if plan s" NULL" SQL+ exit then
         plan PLAN-OUT @ v +REL exit
      ENDOF
   ;MATCH
   b BINDING-SHAPE @ {: x:n :}
   r 0< if
      x 0< if plan PLAN-OUT @ b +BINDING else plan s" NULL::jsonb" SQL+ then
      exit
   then
   x 0< 0= if plan x ROOT r = else false then
   if plan PLAN-OUT @ b +BINDING else plan s" NULL" SQL+ then ;

\ The IF's test in a rel of its own, none for a COALESCE.
: IF-TEST ( ^plan n ^form -- nullable<rel> )
   {: plan e:n f:^ :}
   plan TREE e OP-IF OP? 0= if NULLABLE:NONE exit then
   plan PLAN-OUT @ {: out:^ :} plan NEW-SQL {: v:^ :}
   v plan PLAN-OUT ! plan plan TREE e 0 ARGUMENT@ f 0 ARG-FORM TEST-OF+
   out plan PLAN-OUT ! v NULLABLE:SOME ;

\ The IF's value in root r, its test t appended.
: +IF-ROOT ( ^plan ^rel ^VEC:vector<binding> n -- )
   {: plan t:^ bs:^ r:n :}
   plan s" (CASE " SQL+ plan PLAN-OUT @ t +REL
   plan s"  WHEN true THEN " SQL+ plan bs 0 VEC:AT r +ROOT-VALUE
   plan s"  WHEN false THEN " SQL+ plan bs 1 VEC:AT r +ROOT-VALUE
   plan s"  END)" SQL+ ;

\ Argument e of form f's value in root r, from a work binding whose region
\ holds the rels its value and its columns make.
: +ARG-ROOT ( ^plan n ^form n -- )
   {: plan e:n f:^ r:n :} plan WORK-BINDING {: b:^ rg:^ m0:n m1:n :}
   plan rg [: plan e f b SET-CHOICE plan b r +ROOT-VALUE ;] IN-WORK
   plan rg m0 m1 END-WORK ;

\ The COALESCE's coalesce in root r, each argument written as it is made.
: COALESCE-SQL ( ^plan n ^form n -- ^rel )
   {: plan e:n f:^ r:n :}
   plan PLAN-OUT @ {: out:^ :} plan NEW-SQL {: v:^ :}
   v plan PLAN-OUT ! plan s" coalesce(" SQL+
   plan e f [: if plan s" ," SQL+ then
      f swap ARG-FORM plan -rot r +ARG-ROOT ;] 0 false EACH-BOUND 2drop
   plan s" )" SQL+
   out plan PLAN-OUT ! v ;

\ The last choice needs no bound test: where it is unbound its value is
\ NULL, as the CASE's would be.
: +FIRST-BOUND ( ^plan ^VEC:vector<binding> n -- )
   {: plan bs:^ r:n :}
   bs VEC:COUNT 1- {: last:n :}
   last 0= if plan bs 0 VEC:AT r +ROOT-VALUE exit then
   plan s" (CASE" SQL+
   last 0 ?do
      plan s"  WHEN " SQL+ plan bs i VEC:AT +IS-BOUND
      plan s"  THEN " SQL+ plan bs i VEC:AT r +ROOT-VALUE
   loop plan s"  ELSE " SQL+ plan bs last VEC:AT r +ROOT-VALUE
   plan s"  END)" SQL+ ;

\ The choice's value in root r: an IF's by its test t, a COALESCE's, t
\ none, its first bound arm's.
: ROOT-SQL ( ^plan nullable<rel> ^VEC:vector<binding> n -- ^rel )
   {: plan t bs:^ r:n :}
   plan PLAN-OUT @ {: out:^ :} plan NEW-SQL {: v:^ :}
   v plan PLAN-OUT !
   t MATCH nullable
      none OF plan bs r +FIRST-BOUND ENDOF
      some OF {: test:^ :} plan test bs r +IF-ROOT ENDOF
   ;MATCH
   out plan PLAN-OUT ! v ;

\ The spread of choice e of form f, parts of shapes rs, over its values bs,
\ and its choice.
: SELECT-SPREAD ( ^plan n ^form ^VEC:vector<binding> ^VEC:vector<n>
      -- ^spread ^chosen )
   {: plan e:n f:^ bs:^ rs:^ :}
   plan AL [type] chosen ALLOC:NEW {: c:^ :}
   plan e f IF-TEST c CHOSEN-TEST ! bs c CHOSEN-ARMS !
   plan AL rs VEC:COUNT [type] spread-part VEC:NEW-N {: ps:^ :}
   rs VEC:COUNT 0 ?do
      rs i VEC:AT @ {: x:n :}  ps i VEC:AT {: p:^ :}
      x p SPREAD-PART-SHAPE !
      x 0< if GENERIC else plan x ROOT then {: r:n :}
      plan c CHOSEN-TEST @ bs r ROOT-SQL PART-SOURCE-WRITTEN
      p SPREAD-PART-SOURCE !
   loop
   plan AL [type] spread ALLOC:NEW {: sp:^ :}
   s" " sp SPREAD-ALIAS ! ps sp SPREAD-PARTS !
   c NULLABLE:SOME sp SPREAD-CHOSEN ! sp c ;

\ The choice's term: an IF's CASE of its arms' terms, a COALESCE's coalesce.
: CHOSEN-TERM ( ^plan ^chosen -- ^rel )
   {: plan c:^ :} c CHOSEN-ARMS @ {: bs:^ :}
   plan PLAN-OUT @ {: out:^ :} plan NEW-SQL {: v:^ :}
   v plan PLAN-OUT !
   c CHOSEN-TEST @ NULLABLE:SOME? if
      plan c [: bs swap VEC:AT v swap +TERM ;] s" " +CHOOSE
   else
      plan s" coalesce(" SQL+
      bs VEC:COUNT 0 ?do
         i 0<> if plan s" ," SQL+ then plan v bs i VEC:AT +TERM
      loop plan s" )" SQL+
   then out plan PLAN-OUT ! v ;

: SELECT-VALUE ( ^plan n ^form ^binding -- )
   {: plan e:n f:^ b:^ :}
   f FORM-ROOTS @ MATCH nullable
      none OF
         f FORM-SHAPE@ {: x:n :} plan x ROOT {: r:n :}
         plan TREE e OP-COALESCE OP? if plan e f r COALESCE-SQL
         else
            plan e f CHOICE-VALUES {: bs:^ :}
            plan plan e f IF-TEST bs r ROOT-SQL
         then {: v:^ :}
         b -1 x v s" " SET-BINDING
      ENDOF
      some OF {: rs:^ :}
         plan e f CHOICE-VALUES {: bs:^ :}
         plan e f bs rs SELECT-SPREAD {: sp:^ c:^ :}
         plan c CHOSEN-TERM {: term:^ :}
         b -1 GENERIC term s" " SET-BINDING sp NULLABLE:SOME b BINDING-SPREAD !
      ENDOF
   ;MATCH false b BINDING-ALWAYS! ;

: VALUE-SQL+ ( ^plan n ^form -- )
   {: plan e:n f:^ :} plan TREE {: state :}
   f FORM-SHAPE@ 0< if plan e f GENERIC-TERM+ exit then
   state e AGGREGATE? if
      plan PLAN-OUT @ plan e AGGREGATE-OF AGGREGATE-CALL-SQL @ +REL exit
   then
   f FORM-TEST? if plan e f BOOLEAN+ exit then
   state e OP-SUBSTR OP? if plan e f SUBSTR+ exit then
   state e INTEGER-CAST? if plan e f INTEGER+ exit then
   plan e f TEXT+ ;

\ Whether SELECT-VALUE makes the value of operand e of form f, RESOLVED.
: SELECTED? ( ^plan n ^form -- bool )
   {: plan e:n f:^ :} plan TREE {: state :}
   state e NODE-K N-CALL <> if false exit then
   state e NODE-OP@ OP-COALESCE OP-IF BETWEEN? f VALUED? and ;

\ Operand e0 of form f0 RESOLVED, and whether b became its value: a variable's,
\ a constant's or a choice's is a binding before its SQL is written.
: MADE-VALUE ( ^plan n ^form ^binding -- n ^form bool )
   {: plan e0:n f0:^ b:^ :} plan e0 f0 RESOLVED {: e:n f:^ o :}
   o MATCH nullable
      none OF ENDOF
      some OF @ b ! e f true exit ENDOF
   ;MATCH
   plan TREE {: state :}
   state e CONSTANT? if plan e b SET-CONSTANT e f true exit then
   plan e f SELECTED? if plan e f b SELECT-VALUE e f true exit then
   e f false ;

: COMPUTE-VALUE ( ^plan n ^form ^binding -- )
   {: plan e0:n f0:^ b:^ :} plan e0 f0 b MADE-VALUE {: e:n f:^ made:bool :}
   made if exit then
   plan PLAN-OUT @ {: out:^ :} plan NEW-SQL {: v:^ :}
   v plan PLAN-OUT ! plan e f VALUE-SQL+ out plan PLAN-OUT !
   b -1 f FORM-SHAPE@ v s" " SET-BINDING false b BINDING-ALWAYS! ;

\ Writes the value q makes of e of form f in a work binding.
: WORK+ ( ^plan n ^form [ ^plan n ^form ^binding -- ] -- )
   {: plan e:n f:^ q :} plan WORK-BINDING {: b:^ rg:^ m0:n m1:n :}
   plan rg [: plan e f b q execute ;] IN-WORK
   plan PLAN-OUT @ b +BINDING plan rg m0 m1 END-WORK ;

\ Operand e0 of form f0's value, as MADE-VALUE makes it: a constant's or a
\ choice's from a work binding.
: WRITE-VALUE ( ^plan n ^form -- )
   {: plan e0:n f0:^ :} plan e0 f0 RESOLVED {: e:n f:^ o :}
   o MATCH nullable
      none OF ENDOF
      some OF plan PLAN-OUT @ swap +BINDING exit ENDOF
   ;MATCH
   plan TREE e CONSTANT? if plan e f [: nip SET-CONSTANT ;] WORK+ exit then
   plan e f SELECTED? if plan e f [: SELECT-VALUE ;] WORK+ exit then
   plan e f VALUE-SQL+ ;

: VALUE+ ( ^plan n ^form -- )
   {: plan node:n f:^ :}
   f FORM-SHAPE@ {: x:n :}
   x 0< if plan node f GENERIC-TERM+ exit then
   plan PLAN-OUT @ plan x SHAPE@ SHAPE-OUT @ +OPEN-CALL
   plan node f VALUE-OF+ plan s" )" SQL+ ;

\ The expression's term.
: EXPRESSION+ ( ^plan n ^form -- )
   {: plan node:n f:^ :}
   f FORM-TEST? 0= if
      plan node f SPLIT-OF MATCH nullable
         none OF ENDOF
         some OF {: b:^ :} plan node f b ['] VALUE+ false SPREAD+ exit ENDOF
      ;MATCH
   then plan node f VALUE+ ;

\ e is a condition's root.
: WHOLE-TEST+ ( ^plan n nullable<form> -- )
   {: plan e:n f :}
   plan PLAN-CONDITION @ {: was:n :} e plan PLAN-CONDITION !
   plan e f LOGICAL+ was plan PLAN-CONDITION ! ;

: +WHOLE-VALUE ( ^plan ^rel n -- )
   {: plan v:^ e:n :} plan WORK-ARENA {: work:^ :}
   work ARENA:MARK {: m0:n :} plan e FORM-OF {: f:^ :}
   plan e f WORK-VALUE nip {: b:^ rg:^ m1:n :}
   v b +BINDING plan rg m0 m1 END-WORK ;

: INSTALL-FORMS ( -- )
   ['] EXPRESSION+ is TERM-OF+ ['] TEST+ is TEST-OF+
   ['] +BINDING-BOUND is +IS-BOUND
   ['] WRITE-VALUE is VALUE-OF+ ['] COMPUTE-VALUE is VALUE-AT
   ['] NODE-FORM is FORM-OF
   ['] WHOLE-TEST+ is SQL-TEST
   ['] +WHOLE-VALUE is +VALUE-OF ;

INSTALL-FORMS

;package
