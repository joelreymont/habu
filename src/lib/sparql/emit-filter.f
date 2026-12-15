\ FILTERs: native comparison classes, implied equalities and the tests
\ they add.
\
\ A comparison (`=`, `!=`, `<`, `<=`, `>`, `>=`, IN or NOT IN of a list)
\ lowers to SQL's own on the native columns, which an index on the
\ column (a date's, one on its `day`) serves, when one operand is a
\ natively bound variable or an expression whose value is native, and
\ all are numbers, all strings, all instants, all times, all booleans or
\ all dates: a value of a numeric shape holding xsd:integer and
\ xsd:decimal or a literal of xsd:decimal, a type derived from it,
\ xsd:float or xsd:double, but a float or double both left of an IN and
\ among its members, a value of a text shape holding xsd:string or a
\ literal with no language tag and no datatype but xsd:string, a
\ variable bound to a timestamptz shape holding
\ xsd:dateTime or an xsd:dateTime literal, a variable bound to a time
\ shape holding xsd:time or an xsd:time literal whose zone is none, `Z`,
\ `+00:00` or `-00:00`, a variable bound to a boolean shape holding
\ xsd:boolean or an xsd:boolean literal written `true` or `false`, or
\ one variable bound to a shape with a `day`
\ holding no datatype but xsd:date, xsd:gYear and xsd:gYearMonth,
\ compared as its `day`, and xsd:date literals; two date variables stay
\ generic: the generic call finds a year's or month's term equal to
\ itself, its `day` NULL. An instant or date literal is read by
\ sparql.instant, as the generic call reads it: a value without a zone
\ as UTC's, where a cast reads it in the session's zone; a time literal
\ by sparql.time_of_day. A date compares as date with timestamp, never
\ timestamptz, which reads the session's zone; a year's or month's `day`
\ is NULL, as the generic call is. `=`, `!=`, IN, NOT IN and sameTerm of
\ values natively bound in shapes of one root that holds IRIs alone compare
\ their columns: there one value is one IRI. A settled IF, one whose test the
\ operand shapes answer, stands for the variable it chooses wherever this
\ names a native binding or a natively bound variable. Strings order by
\ code point, as SPARQL's do: COLLATE "C", which only an index COLLATE "C"
\ serves; `=`, `!=`, IN and NOT IN take the columns' one deterministic
\ collation, or "pg_unicode_fast" for an LCASE or UCASE compared with a
\ constant, under either of which strings are equal exactly when their code
\ points are, so an index on the column, or on its LCASE or UCASE, serves them.
\ NOT IN of a keyed native binding and IRIs alone, one with a key, and `!=` of
\ one and an IRI with a key, either way round, lower to the negation of the
\ binding's key match: a row that holds an IRI has one of its keys, so the
\ match is NULL only where the binding is unbound; an IRI with no key matches
\ nothing. Any other `=`, `!=` or sameTerm of a native binding whose shape
\ holds IRIs alone and an IRI, either way round, and IN or NOT IN of one and a
\ list of IRIs compare its column with each IRI's `in`: plain for `=`, sameTerm
\ and IN a condition's root reaches through `&&` and `||` alone, where NULL
\ drops the row as false does and the planner's estimates see the compare,
\ else coalesced to false, to true for `!=` and NOT IN: an IRI whose `in` is
\ NULL equals no term the shape holds; a literal stays generic. Any other
\ lowered comparison answers as the generic call does; an unbound operand
\ and an ill-typed number, instant, time or date are NULL in both. A
\ float or double literal d meets a number x as SPARQL promotes x to d's
\ type: x is compared with the edges of the decimals that round to d, and
\ an IN or NOT IN with one is the OR, or its negation, of each member's
\ `=`. Each other conjunct of such a test that is `=` of a natively bound
\ variable and an IRI or a plain or language-tagged string, either way
\ round, IN a list of only those, or sameTerm of it and any constant also
\ adds the native equality it implies. A keyed native binding's implied
\ equality with an IRI or a plain string is its key match, one for an IN list,
\ which a lowered `=` or IN of it adds too. Each other native equality with a
\ constant, or IN of constants, of a column with a `digest` f, implied or
\ lowered, but a `day` compare or one with a float or double compared as a
\ number, also adds f(column) = f(value), or f(column) IN their f. A lowered
\ `=` of such a column and a computed value that reads no variable the filter
\ sees and no aggregate, and calls no RAND, UUID or STRUUID, compares
\ (column, f(column)) with a subquery's (value, f(value)), which PostgreSQL
\ computes once, so an index finds the rows; any other computed value keeps
\ its one compare, which PostgreSQL can hash. A conjunct that is a
\ lowered `<`, `<=`, `>` or `>=` of a number, instant or time column whose
\ `digest` f the store lists in `ordered` and a constant also adds
\ f(column) <= f(value) where the column is the lesser side, else >=, a
\ float or double's value the edge its compare meets; a lowered `=` of
\ one and a float or double adds both edges'. Each conjunct of the test
\ stays and decides, except such an `=` that is not lowered, an `=`, sameTerm
\ or IN whose implied equality is a key match, such an IN that is not lowered
\ of a binding with no key, and an `=` of such a computed value, which the
\ equality each adds states exactly, and an `=`, sameTerm or IN a read's pair
\ states, which adds nothing.

require src/lib/sparql/store.f
require src/lib/sparql/syntax.f
require src/lib/sparql/parse.f
require src/lib/sparql/lex.f
require src/lib/sparql/iri.f
require src/lib/vector.f
require src/lib/sparql/expression.f
require src/lib/sparql/validate.f
require src/lib/sparql/statement.f
require src/lib/sparql/write.f
require src/lib/sparql/emit-plan.f
require src/lib/sparql/emit-parameter.f
require src/lib/sparql/emit-binding.f
require src/lib/sparql/emit-candidate.f
require src/lib/sparql/emit-triple.f
require src/lib/sparql/emit-narrow.f

package SPARQL
private

\ A layer of the scope's own bindings over the substitution, with no
\ condition: each slot meets it.
: SEEN ( ^ALLOC:allocator ^plan ^VEC:vector<binding> -- ^layer )
   {: al:^ plan scope:^ :}
   al [type] layer ALLOC:NEW {: l:^ :}
   scope l LAYER-BINDINGS ! plan PLAN-OUTER @ l LAYER-UNDER ! l ;

\ Whether the datatypes are xsd:date, xsd:gYear and xsd:gYearMonth alone.
: DATES$? ( ^VEC:vector<datatype> -- bool )
   {: list:^ :}
   list VEC:COUNT 0 ?do
      list i VEC:AT DATATYPE-IRI @ {: d:str :}
      d XSD-DATE$ STR:=
      d s" http://www.w3.org/2001/XMLSchema#gYear" STR:= or
      d s" http://www.w3.org/2001/XMLSchema#gYearMonth" STR:= or
      0= if false unloop exit then
   loop true ;

: INSTANTS? ( ^plan n -- bool ) CLASS-INSTANTS HAS-CLASS? ;

: TIMES? ( ^plan n -- bool ) CLASS-TIMES HAS-CLASS? ;

\ Whether shape k has a `day` and holds the datatypes DATES$? admits,
\ its values dates.
: DAYS? ( ^plan n -- bool )
   SHAPE@ {: y:^ :}
   y SHAPE-DAY @ STR:LEN 0= if false exit then
   y SHAPE-HOLDS @ MATCH holds
      any OF false ENDOF
      uris OF false ENDOF
      literals OF DATES$? ENDOF
   ;MATCH ;

\ Whether shape k holds IRIs alone.
: IRIS? ( ^plan n -- bool )
   SHAPE@ SHAPE-HOLDS @ MATCH holds
      any OF false ENDOF
      uris OF true ENDOF
      literals OF drop false ENDOF
   ;MATCH ;

\ Operand e of form f followed through the arms settled IFs choose: the
\ operand reached, its form, and its binding where the scope binds it.
: RESOLVED ( ^plan n ^form -- n ^form nullable<binding> )
   {: plan e:n f:^ :} plan TREE {: state :}
   state e VARIABLE? if
      plan plan PLAN-SCOPE @ plan e VAR LOOKUP {: b :}
      b NULLABLE:SOME? if e f b exit then
   then
   f FORM-CHOSEN c@ {: k:n :}
   k 0= if e f NULLABLE:NONE exit then
   plan state e k ARGUMENT@ f k ARG-FORM RECURSE ;

\ The native binding of a variable, or of the one a settled IF chooses;
\ looked up after the IF's forms are cut, so no cut frees a join.
: NATIVE-VAR ( ^plan n -- nullable<binding> )
   {: plan e:n :} plan TREE {: state :}
   state e NODE-K N-CALL = if
      state e OP-IF OP? 0= if NULLABLE:NONE exit then
      plan WORK-ARENA {: work:^ :} work ARENA:MARK {: m0:n :}
      plan e plan e FORM-OF RESOLVED 2drop work m0 ARENA:CUT {: v:n :}
      state v NODE-K N-CALL = if NULLABLE:NONE exit then
      plan v RECURSE exit
   then
   state e NODE-K N-VAR <> if NULLABLE:NONE exit then
   plan plan PLAN-SCOPE @ plan e VAR LOOKUP MATCH nullable
      none OF NULLABLE:NONE ENDOF
      some OF
         dup BINDING-SHAPE @ 0< if drop NULLABLE:NONE else NULLABLE:SOME then
      ENDOF
   ;MATCH ;

\ The expression's NATIVE-VAR binding where its shape is boolean.
: BOOLEAN-VAR ( ^plan n -- nullable<binding> )
   {: plan node:n :}
   plan node NATIVE-VAR MATCH nullable
      none OF NULLABLE:NONE ENDOF
      some OF {: b:^ :}
         plan b BINDING-SHAPE @ BOOLEANS?
         if b NULLABLE:SOME else NULLABLE:NONE then
      ENDOF
   ;MATCH ;

\ The classes of a comparison's operands that compare natively.
1 constant NUMERIC
2 constant TEXTUAL
3 constant INSTANT
4 constant DAY
5 constant TIME
6 constant BOOLEAN
\ An IRI's class is IRIS plus its shape's root, so IRIS stays the last class.
7 constant IRIS

\ Whether the time has no zone or UTC's, which keeps it on its day; an
\ ill-formed one that passes is NULL natively and generically.
: UTC-TIME? ( str -- bool )
   {: t:str :}
   t s" Z" STR:ENDS-WITH? t s" +00:00" STR:ENDS-WITH? or
   t s" -00:00" STR:ENDS-WITH? or if true exit then
   t STR:LEN 6 < if true exit then
   t STR:DATA t STR:LEN + 6 - c@ {: c:n :}
   c [char] + <> c [char] - <> and ;

: FLOATING? ( ^plan n -- bool )
   {: plan e:n :}
   plan TREE e NODE-K N-LITERAL <> if false exit then
   plan e NODE-KNOWN KNOWN-TERM-DATATYPE @ FLOAT-TYPE? ;

\ The class datatype IRI d gives a literal before its text is read.
: IRI-CLASS ( str -- n )
   {: d:str :}
   d NUMERIC-TYPE? if NUMERIC exit then
   d XSD-STRING$ STR:= if TEXTUAL exit then
   d XSD-DATETIME$ STR:= if INSTANT exit then
   d XSD-DATE$ STR:= if DAY exit then
   d XSD-BOOLEAN$ STR:= if BOOLEAN exit then
   d XSD-TIME$ STR:= if TIME else 0 then ;

\ The class literal e's datatype gives it, worked out once per datatype.
: KEPT-CLASS ( ^plan n -- n )
   {: plan e:n :} plan TREE {: state :}
   state e NODE-B@ 0<> if 0 exit then
   state e NODE-A@ {: dtype:n :}
   dtype 0= if TEXTUAL exit then
   plan dtype DATATYPE@ {: m:^ :}
   m DATATYPE-MEMBER-CLASS @ 0= if
      m DATATYPE-MEMBER-IRI @ IRI-CLASS 1+ m DATATYPE-MEMBER-CLASS !
   then m DATATYPE-MEMBER-CLASS @ 1- ;

\ The class of literal e, 0 for none.
: DATATYPE-CLASS ( ^plan n -- n )
   {: plan e:n :}
   plan e KEPT-CLASS {: c:n :}
   c BOOLEAN <> c TIME <> and if c exit then
   plan TREE e TEXT$ {: t:str :}
   c BOOLEAN = if t BOOLEAN-TEXT? else t UTC-TIME? then
   if c else 0 then ;

\ The literal's class, 0 for none.
: LITERAL-CLASS ( ^plan n -- n )
   {: plan e:n :}
   plan TREE e NODE-K N-LITERAL <> if 0 exit then
   plan e DATATYPE-CLASS ;

\ The class of operand e, whose form has shape y.
: OPERAND-CLASS ( ^plan n n -- n )
   {: plan e:n y:n :}
   y 0< if plan e LITERAL-CLASS exit then
   plan y NUMBERS? if NUMERIC exit then
   plan y STRINGS? if TEXTUAL exit then
   plan y INSTANTS? if INSTANT exit then
   plan y DAYS? if DAY exit then
   plan y TIMES? if TIME exit then
   plan y BOOLEANS? if BOOLEAN exit then
   plan y IRIS? if IRIS plan y ROOT + else 0 then ;

\ Folds class x into class c of the operands before it, -1 before the
\ first: 0 once two differ or one has none.
: JOIN-CLASS ( n n -- n )
   {: c:n x:n :}
   c 0< if x exit then
   c x = if c else 0 then ;

\ The digest operand e's value of form f has, without writing it.
: VALUE-DIGEST ( ^plan n ^form -- str )
   RESOLVED nip nip MATCH nullable
      none OF s" " ENDOF
      some OF BINDING-DIGEST @ ENDOF
   ;MATCH ;

\ Operand i, 0 or 1, of binary node e.
: PAIR-OPERAND ( ^syntax n n -- n )
   {: state e:n i:n :}
   i 0= if state e NODE-A@ else state e NODE-B@ then ;

\ The index of the first native operand of the pair of form f, else -1.
: FIRST-NATIVE ( ^form -- n )
   {: f:^ :}
   f 0 ARG-FORM FORM-SHAPE@ 0< 0= if 0 exit then
   f 1 ARG-FORM FORM-SHAPE@ 0< 0= if 1 else -1 then ;

\ The digest of the first native operand of comparison e of form f; it
\ writes nothing.
: PAIR-DIGEST ( ^plan n ^form -- str )
   {: plan e:n f:^ :} f FIRST-NATIVE {: i:n :}
   i 0< if s" " exit then
   plan plan TREE e i PAIR-OPERAND f i ARG-FORM VALUE-DIGEST ;

\ The shape of the first native operand of the comparison of form f, else
\ -1.
: PAIR-SHAPE ( ^form -- n )
   {: f:^ :} f FIRST-NATIVE {: i:n :}
   i 0< if -1 else f i ARG-FORM FORM-SHAPE@ then ;

\ The class comparison e of form f compares its operands in, else 0, as for
\ `<`, `<=`, `>` or `>=` of IRIs, an error in SPARQL.
: PAIR-CLASS ( ^plan n ^form -- n )
   {: plan e:n f:^ :} plan TREE {: state :}
   f 0 ARG-FORM FORM-SHAPE@ {: ya:n :}
   f 1 ARG-FORM FORM-SHAPE@ {: yb:n :}
   ya 0< yb 0< and if 0 exit then
   plan state e NODE-A@ ya OPERAND-CLASS
   plan state e NODE-B@ yb OPERAND-CLASS JOIN-CLASS {: c:n :}
   c IRIS >= state e NODE-OP@ OP-EQ OP-NE BETWEEN? 0= and if 0 exit then
   c DAY <> if c exit then
   ya 0< yb 0< or if c else 0 then ;

\ The shape of the first native operand of `a IN (list)` of form f, else
\ -1.
: IN-SHAPE ( ^form -- n )
   {: f:^ :}
   f ARG-COUNT 0 ?do
      f i ARG-FORM FORM-SHAPE@ dup 0< 0= if unloop exit then drop
   loop -1 ;

\ Whether a member of `a IN (list)` is an xsd:float or xsd:double literal.
: FLOATING-MEMBER? ( ^plan n -- bool )
   {: plan e:n :} plan TREE {: state :}
   state e NODE-B@ begin dup 0<> while
      {: each:n :}
      plan state each NODE-A@ FLOATING? if true exit then
      state each NODE-B@
   repeat drop false ;

\ Folds operand e of form fe into class c of the operands before it, as
\ JOIN-CLASS, and into the count of their native ones.
: JOIN-OPERAND ( ^plan n n n ^form -- n n )
   {: plan c:n natives:n e:n fe:^ :}
   fe FORM-SHAPE@ {: y:n :}
   c plan e y OPERAND-CLASS JOIN-CLASS
   y 0< if natives else natives 1+ then ;

\ The class `a IN (list)` of form f compares its operands in, else 0, as
\ for an empty list: SQL's IN takes none.
: IN-CLASS ( ^plan n ^form -- n )
   {: plan e:n f:^ :} plan TREE {: state :}
   state e NODE-B@ 0= if 0 exit then
   plan state e NODE-A@ FLOATING? plan e FLOATING-MEMBER? and if 0 exit then
   plan -1 0 state e NODE-A@ f 0 ARG-FORM JOIN-OPERAND
   1 state e NODE-B@ begin dup 0<> while
      {: c:n natives:n i:n each:n :}
      plan c natives state each NODE-A@ f i ARG-FORM JOIN-OPERAND
      i 1+ state each NODE-B@
   repeat 2drop {: c:n natives:n :}
   natives 0= if 0 exit then
   c DAY = natives 1 > and if 0 else c then ;

\ IN-CLASS of `a IN (list)` e, formed here.
: IN-CLASS-OF ( ^plan n -- n )
   {: plan e:n :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan e plan e FORM-OF IN-CLASS work mark ARENA:CUT ;

\ Operand e's native binding where its shape holds IRIs alone.
: IRI-VAR ( ^plan n -- nullable<binding> )
   {: plan e:n :}
   plan e NATIVE-VAR MATCH nullable
      none OF NULLABLE:NONE ENDOF
      some OF {: b:^ :}
         plan b BINDING-SHAPE @ IRIS?
         if b NULLABLE:SOME else NULLABLE:NONE then
      ENDOF
   ;MATCH ;

\ Of operands a and b, an IRI-VAR one and an IRI the other, either
\ way round: its binding and the IRI; none and 0 for any other.
: IRI-PAIR ( ^plan n n -- nullable<binding> n )
   {: plan a:n b:n :} plan TREE {: state :}
   plan a IRI-VAR {: ka :}
   ka NULLABLE:SOME? state b NODE-K N-IRI = and if ka b exit then
   plan b IRI-VAR {: kb :}
   kb NULLABLE:SOME? state a NODE-K N-IRI = and if kb a exit then
   NULLABLE:NONE 0 ;

: IRI-LIST? ( ^syntax n -- bool )
   {: state e:n :}
   state e NODE-B@ {: list:n :}
   list 0= if false exit then
   list begin dup 0<> while
      {: each:n :}
      state state each NODE-A@ NODE-K N-IRI = 0= if false exit then
      state each NODE-B@
   repeat drop true ;

: IRI-IN-VAR ( ^plan n -- nullable<binding> )
   {: plan e:n :} plan TREE {: state :}
   state e IRI-LIST? 0= if NULLABLE:NONE exit then
   plan state e NODE-A@ IRI-VAR ;

\ Appends `f(` the term node's value `,` its datatype `)`: SQL reader f
\ of a literal's value, such as sparql.instant.
: +READ-LITERAL ( ^plan ^rel str n -- )
   {: plan v:^ f:str e:n :}
   v f +SQL v s" (" +SQL plan v e +TERM-ARG v s" ->>'value'," +SQL
   plan v e +TERM-ARG v s" ->>'datatype')" +SQL ;

\ Appends operand e of class c, native value b, beside shape y; a number
\ reads through sparql.numeric: y's `in` is NULL for a term y lacks.
: +NATIVE ( ^plan ^rel n n n nullable<binding> -- )
   {: plan v:^ c:n y:n e:n b :}
   b MATCH nullable
      none OF ENDOF
      some OF {: k:^ :}
         c DAY = if
            v plan k BINDING-SHAPE @ SHAPE@ SHAPE-DAY @ k +CALL-OF exit
         then
         v k +BINDING exit
      ENDOF
   ;MATCH
   c NUMERIC = if plan v s" sparql.numeric" e +CALL-TERM exit then
   c INSTANT = if plan v s" sparql.instant" e +READ-LITERAL exit then
   c TIME = if plan v s" sparql.time_of_day" e +READ-LITERAL exit then
   c DAY = if
      v s" timezone('UTC'," +SQL plan v s" sparql.instant" e +READ-LITERAL
      v s" )" +SQL exit
   then
   plan v plan y SHAPE@ SHAPE-IN @ e +CALL-TERM ;

\ Whether native binding k's shape holds constant c.
: HOLDS-CONSTANT? ( ^plan ^binding n -- bool )
   {: plan k:^ c:n :}
   plan k BINDING-SHAPE @ plan c NODE-KNOWN HOLDS? ;

\ Adds condition v on native binding k, which drops a NULL of k.
: +STRICT-ON ( ^plan ^clause ^rel ^binding -- )
   BINDING-SQL @ NULLABLE:SOME NULLABLE:NONE +STRICT ;

\ Appends the key match of native binding k with constant c, which k's key
\ fits: the store makes it the same as k = c.
: +KEY-TERM ( ^plan ^rel ^binding ^key n -- )
   {: plan v:^ k:^ key:^ c:n :}
   plan c key k BINDING-ALIAS @ v +KEY-MATCH drop ;

\ Appends that native binding k, which no key fits, is constant c: k = c in
\ k's type or k = in(c) where held, else `false`.
: +HELD-TERM ( ^plan ^rel ^binding n bool -- )
   {: plan v:^ k:^ c:n held:bool :}
   held 0= if v s" false" +SQL exit then
   plan v k +OPEN-GUARD plan v k +BARE v s"  = " +SQL
   k BINDING-SHAPE @ {: shape:n :}
   plan v shape plan c NODE-KNOWN +TYPED? 0= if
      plan v plan shape SHAPE@ SHAPE-IN @ c +CALL-TERM
   then v k +CLOSE-GUARD ;

\ Appends that native binding k, which no key fits, is a member of the list:
\ `k IN (c1,...)`, each in k's type or in(c), over those k holds, else `false`.
: +FIXED-IN ( ^plan ^binding n ^rel -- )
   {: plan k:^ list:n v:^ :}
   plan k BINDING-SHAPE @ SHAPE@ SHAPE-IN @ {: f:str :}
   plan NEW-SQL {: ins:^ :}
   list begin dup 0<> while
      {: each:n :}
      plan TREE each NODE-A@ {: c:n :}
      plan k c HOLDS-CONSTANT? if
         ins s" ," +SEP
         plan ins k BINDING-SHAPE @ plan c NODE-KNOWN +TYPED? 0= if
            plan ins f c +CALL-TERM
         then
      then
      plan TREE each NODE-B@
   repeat drop
   ins EMPTY? if v s" false" +SQL exit then
   plan v k +OPEN-GUARD plan v k +BARE v s"  IN (" +SQL v ins +REL
   v s" )" +SQL v k +CLOSE-GUARD ;

\ Appends `d(x)` for operand x of class c.
: +DIGEST-NATIVE ( ^plan ^rel str n ^binding n -- )
   {: plan v:^ d:str c:n k:^ x:n :}
   v d +OPEN-CALL
   plan v c k BINDING-SHAPE @ x NULLABLE:NONE +NATIVE
   v s" )" +SQL ;

\ Whether digest d meets constant x of class c: a float or double x can
\ equal a number of another digest, as 0.1 = 0.1e0.
: DIGEST-READ? ( ^plan str n n -- bool )
   {: plan d:str c:n x:n :}
   d STR:LEN 0= if false exit then
   c NUMERIC = plan x FLOATING? and 0= ;

\ Adds `d(k) = d(x)` for native k's digest d, x of class c, where
\ DIGEST-READ?.
: +VALUE-DIGEST ( ^plan ^binding n n ^clause -- )
   {: plan k:^ c:n x:n where:^ :}
   k BINDING-DIGEST @ {: d:str :}
   plan d c x DIGEST-READ? 0= if exit then
   plan NEW-SQL {: v:^ :} plan v k +OPEN-GUARD plan v d k +APPLY-BARE
   v s"  = " +SQL plan v d c k x +DIGEST-NATIVE v k +CLOSE-GUARD
   plan where v k +STRICT-ON ;

\ Adds that operand e, native as k, is constant c: its key match where k's
\ key fits c, else +HELD-TERM unless lowered; if c is held, the digest compare.
: +FIXED ( ^plan n n bool ^clause -- )
   {: plan e:n c:n lowered:bool where:^ :}
   plan TREE c CONSTANT? 0= if exit then
   plan e NATIVE-VAR MATCH nullable
      none OF exit ENDOF
      some OF ENDOF
   ;MATCH {: k:^ :}
   k BINDING-KEY@ MATCH nullable
      none OF ENDOF
      some OF {: key:^ :}
         plan k BINDING-SHAPE @ c KEY-HOLDS? if
            plan NEW-SQL {: v:^ :} plan v k key c +KEY-TERM
            plan where v k +STRICT-ON exit
         then
      ENDOF
   ;MATCH
   plan k c HOLDS-CONSTANT? {: held:bool :}
   lowered 0= if
      plan NEW-SQL {: v:^ :} plan v k c held +HELD-TERM
      plan where v k +STRICT-ON
   then
   held if plan k 0 c where +VALUE-DIGEST then ;

: +FIXED-EITHER ( ^plan n n bool ^clause -- )
   {: plan a:n b:n lowered:bool where:^ :}
   plan a b lowered where +FIXED plan b a lowered where +FIXED ;

\ Whether PARSE marked node n volatile.
: VOLATILE? ( ^syntax n -- bool ) NODE-FLAGS@ F-VOLATILE and 0<> ;

\ Whether test holds of a variable at or below node top; of a sub-SELECT,
\ only of a name it projects. An EXISTS group reads each the scope binds.
: READS-ANY? ( ^plan n [ n -- bool ] -- bool )
   {: plan top:n test :} plan TREE {: state :}
   top begin dup 0<> while
      {: node:n :} state node NODE-K N-SELECT = if
         state node QUERY-NAMES begin dup 0<> while
            {: list:n :} plan state list NODE-A@ FOUND-VAR {: var:n :}
            var 0< 0= if var test execute if true exit then then
            state list NODE-B@
         repeat drop 0
      else
         plan node FOUND-VAR {: var:n :}
         var 0< 0= if var test execute if true exit then then
         state node NODE-PARTS {: one:n two:n three:n next:n :}
         plan one test RECURSE if true exit then
         plan two test RECURSE if true exit then
         plan three test RECURSE if true exit then
         next
      then
   repeat drop false ;

\ An EXISTS call ends the walk found; any other leaf walks on.
: EXISTS-LEAF ( bool ^syntax n -- bool n )
   {: found:bool state leaf:n :}
   state leaf NODE-K N-CALL = if
      state leaf EXISTS-CALL? if true 0 exit then
   then found state leaf OPERAND ;

\ The nested group that is the group's only pattern, the rest FILTERs,
\ else 0.
: SOLE-GROUP ( ^syntax n -- n )
   {: state group:n :}
   0 state group NODE-A@ begin dup 0<> while
      {: found:n list:n :} state list NODE-A@ {: node:n :}
      state node NODE-K {: k:n :}
      k N-FILTER = if found else
         k N-GROUP = found 0= and 0= if 0 exit then
         node
      then
      state list NODE-B@
   repeat drop ;

\ Whether a FILTER calls EXISTS in the group or in the groups below it,
\ each the only pattern but FILTERs of the one before.
: FILTER-CALLS-EXISTS? ( ^syntax n -- bool )
   {: state group:n :}
   group begin dup 0<> while
      {: g:n :} state g NODE-A@ begin dup 0<> while
         {: list:n :} state list NODE-A@ {: part:n :}
         state part NODE-K N-FILTER = if
            false state state part NODE-A@ [: EXISTS-LEAF ;] WALK
            if true exit then
         then
         state list NODE-B@
      repeat drop
      state g SOLE-GROUP
   repeat drop false ;

\ Whether expression e, 0 for none, calls EXISTS.
: EXISTS-CALLED? ( ^syntax n -- bool )
   {: state e:n :}
   e 0= if false exit then
   false state e [: EXISTS-LEAF ;] WALK ;

\ Whether a sub-SELECT's `AS` projections or HAVING call EXISTS.
: SELECT-EXISTS? ( ^syntax n -- bool )
   {: state q:n :}
   state state q NODE-A@ EXISTS-CALLED? if true exit then
   state state q NODE-D@ N-HAVING KIND-NODE {: h:n :}
   h 0<> if state state h NODE-A@ EXISTS-CALLED? else false then ;

\ Whether pattern p is a MINUS, or a FILTER, BIND or sub-SELECT whose own
\ expressions call EXISTS.
: OWN-TEST? ( ^syntax n -- bool )
   {: state p:n :}
   state p NODE-K {: k:n :}
   k N-MINUS = if true exit then
   k N-FILTER = k N-BIND = or if
      state state p NODE-A@ EXISTS-CALLED? exit
   then
   k N-SELECT = if state p SELECT-EXISTS? exit then false ;

\ The two patterns or list cells TESTS? goes on to from p, 0 for none.
: SUB-PATTERNS ( ^syntax n -- n n )
   {: state p:n :}
   state p NODE-K {: k:n :}
   k N-LIST = k N-UNION = or if
      state p NODE-A@ state p NODE-B@ exit
   then
   k N-GROUP = k N-OPTIONAL = or if state p NODE-A@ 0 exit then
   k N-GRAPH = k N-SELECT = or if state p NODE-B@ 0 exit then
   0 0 ;

\ Whether group n holds, at any depth, a MINUS or an EXISTS call: each may nest
\ a SubPlan, unless PostgreSQL pulls the call up into a join; an IN ... IS TRUE
\ or scalar sub-SELECT holding neither nests none.
: TESTS? ( ^syntax n -- bool )
   {: state group:n :}
   group begin dup 0<> while
      {: p:n :}
      state p OWN-TEST? if true exit then
      state p SUB-PATTERNS {: a:n b:n :}
      state a RECURSE if true exit then b
   repeat drop false ;

\ Whether found or the leaf is an aggregate call; what WALK walks next.
: AGGREGATE-FOUND ( bool ^syntax n -- bool n )
   {: found:bool state leaf:n :}
   state leaf AGGREGATE-CALL? if true 0 exit then
   found state leaf OPERAND ;

\ Whether x's value may differ by row: it reads a variable the scope binds
\ or calls an aggregate of its own query, a column of the grouped rows.
: BY-ROW? ( ^plan n -- bool )
   {: plan x:n :}
   false plan TREE x [: AGGREGATE-FOUND ;] WALK if true exit then
   plan x [: plan plan PLAN-SCOPE @ rot BOUND-IN NULLABLE:SOME? ;] READS-ANY? ;

\ K of var's scope binding where it is an always bound column of FROM item
\ `tK` alone: not merged, no pair, no `lookup` join; 0 unbound, -1 any other.
: COLUMN-ROW ( ^plan n -- n )
   {: plan var:n :}
   plan plan PLAN-SCOPE @ var BOUND-IN MATCH nullable
      none OF 0 ENDOF
      some OF {: b:^ :}
         b BINDING-ALWAYS? b BINDING-MERGED? 0= and b BINDING-PAIR? 0= and
         b BINDING-KEY@ LOOKUP-OF NULLABLE:SOME? 0= and
         if b BINDING-ALIAS @ ALIAS-NUMBER else -1 then
         dup 1 < if drop -1 then
      ENDOF
   ;MATCH ;

\ Whether k, a read's COLUMN-ROW, rules out one row at cell row, which
\ takes the first row read; 0 rules out none.
: ROW-CLASH? ( n ^n -- bool )
   {: k:n row:^ :}
   k 0= if false exit then
   k 0< if true exit then
   row @ 0= if k row ! then
   k row @ <> ;

\ K of the one FROM item `tK` whose plain columns alone are what test e
\ reads of the scope, else 0.
: TEST-ROW ( ^plan n -- n )
   {: plan e:n :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan WORK-AL [type] n ALLOC:NEW {: row:^ :} 0 row !
   plan e [: plan swap COLUMN-ROW row ROW-CLASH? ;] READS-ANY?
   if 0 else row @ then work mark ARENA:CUT ;

\ Whether e reaches each EXISTS call it holds through `&&`, `||` and `!`
\ alone: under another operator its SubPlan may be derived onto other rels.
: LOGIC-EXISTS? ( ^syntax n -- bool )
   {: state e:n :}
   state e EXISTS-CALL? if true exit then
   state e OP-AND OP? state e OP-OR OP? or if
      state state e NODE-A@ RECURSE 0= if false exit then
      state state e NODE-B@ RECURSE exit
   then
   state e OP-NOT OP? if state state e NODE-A@ RECURSE exit then
   state e EXISTS-CALLED? 0= ;

\ Counts a read of b in cell n and, where mark, marks the union record b's
\ column reads; true where b's screen is unknown.
: MARK-READ ( ^plan ^binding ^n bool -- bool )
   {: plan b:^ n:^ mark:bool :}
   b BINDING-SCREEN @ {: k:n :}
   k 0= if true exit then
   k 2 >= mark and if true plan PLAN-SCREENS @ k 2 - VEC:AT SCREEN-READ ! then
   1 n +! false ;

\ Whether every scope variable test e reads has a known record, one at least,
\ where e calls EXISTS; marks them where mark, a stopped walk's only add fills.
: SCREEN-READS ( ^plan ^VEC:vector<binding> n bool -- bool )
   {: plan scope:^ e:n mark:bool :}
   plan TREE {: state :}
   state e EXISTS-CALLED? 0= if false exit then
   state e LOGIC-EXISTS? 0= if false exit then
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: m0:n :}
   plan WORK-AL [type] n ALLOC:NEW {: count:^ :} 0 count !
   plan e [: scope swap FIND-VAR dup 0< if drop false
      else scope swap VEC:AT plan swap count mark MARK-READ then ;] READS-ANY?
   0= count @ 0 > and work m0 ARENA:CUT ;

\ MARK-READ of each binding of bs: whether none stopped and bs holds one.
: MARK-ALL ( ^plan ^VEC:vector<binding> -- bool )
   {: plan bs:^ :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan WORK-AL [type] n ALLOC:NEW {: count:^ :} 0 count !
   false bs VEC:COUNT 0 ?do plan bs i VEC:AT count true MARK-READ or loop
   0= bs VEC:COUNT 0<> and work mark ARENA:CUT ;

\ The index of `=` e's computed operand, one value for the statement, and the
\ other's NATIVE-VAR binding with a digest, where e of form f lowers; else -1.
: COMPUTED-OPERAND ( ^plan n ^form -- n nullable<binding> )
   {: plan e:n f:^ :} plan TREE {: state :}
   state e OP-EQ OP? 0= state e VOLATILE? or if -1 NULLABLE:NONE exit then
   state e NODE-A@ {: a:n :} state e NODE-B@ {: b:n :}
   state a CONSTANT? state b CONSTANT? or if -1 NULLABLE:NONE exit then
   plan a NATIVE-VAR {: ka :} plan b NATIVE-VAR {: kb :}
   ka MATCH nullable
      none OF
         kb MATCH nullable
            none OF -1 NULLABLE:NONE exit ENDOF
            some OF 0 swap ENDOF
         ;MATCH
      ENDOF
      some OF kb NULLABLE:SOME? if drop -1 NULLABLE:NONE exit then 1 swap ENDOF
   ;MATCH {: i:n k:^ :}
   k BINDING-DIGEST @ STR:LEN 0= if -1 NULLABLE:NONE exit then
   plan state e i PAIR-OPERAND BY-ROW? if -1 NULLABLE:NONE exit then
   plan e f PAIR-CLASS {: c:n :}
   c 0= c DAY = or c IRIS >= or
   if -1 NULLABLE:NONE else i k NULLABLE:SOME then ;

\ Adds `(k, d(k)) = (SELECT a.v1, d(a.v1) FROM (SELECT x AS v1 OFFSET 0) AS a)`
\ of class c, d k's digest, x node e's value; OFFSET 0 has it computed once.
: +ROW-EQUAL ( ^plan ^binding n n ^binding ^clause -- )
   {: plan k:^ c:n e:n x:^ where:^ :}
   k BINDING-DIGEST @ {: d:str :}
   plan NAMING-ALIAS {: alias:str :}
   plan NEW-SQL {: v:^ :} plan v k +OPEN-GUARD
   v s" (" +SQL plan v k +BARE v s" , " +SQL plan v d k +APPLY-BARE
   v s" ) = (SELECT " +SQL v alias 1 +NAME-OF v s" , " +SQL
   v d +OPEN-CALL v alias 1 +NAME-OF v s" ) FROM (SELECT " +SQL
   plan v c k BINDING-SHAPE @ e x NULLABLE:SOME +NATIVE
   v s"  AS " +SQL v 1 +NAME v s"  OFFSET 0) AS " +SQL v alias +SQL
   v s" )" +SQL v k +CLOSE-GUARD plan where v k +STRICT-ON ;

\ Adds +ROW-EQUAL of `=` e of form f, whose operand i and binding k are its
\ COMPUTED-OPERAND's.
: +COMPUTED ( ^plan n ^form n ^binding ^clause -- )
   {: plan e:n f:^ i:n k:^ where:^ :} plan TREE {: state :}
   state e i PAIR-OPERAND {: x:n :} plan e f PAIR-CLASS {: c:n :}
   plan x f i ARG-FORM WORK-VALUE {: b:^ rg:^ m0:n m1:n :}
   plan k c x b where +ROW-EQUAL plan rg m0 m1 END-WORK ;

\ Whether a read's pair holds operand x's native binding, by its sql, to
\ conjunct e's list: e names the one FILTER and group that list came from.
: HELD-TO? ( ^plan n n -- bool )
   {: plan x:n e:n :}
   plan x NATIVE-VAR MATCH nullable
      none OF false exit ENDOF
      some OF BINDING-SQL @ ENDOF
   ;MATCH {: sql:^ :}
   sql REL-TEXTS @ TEXTS-HOLDS @ MATCH nullable
      none OF false exit ENDOF
      some OF ENDOF
   ;MATCH {: hs:^ :}
   hs VEC:COUNT 0 ?do
      hs i VEC:AT {: h:^ :}
      h PAIR-HOLD-REL @ sql = h PAIR-HOLD-CONJUNCT @ e = and
      if true unloop exit then
   loop false ;

\ Whether `=`, sameTerm or IN e of a variable is stated exactly by the read
\ whose pair holds the variable's binding to e's list, or to the constant alone.
: PAIR-STATED? ( ^plan n -- bool )
   {: plan e:n :} plan TREE {: state :}
   state e OP-IN OP? if plan state e NODE-A@ e HELD-TO? exit then
   state e EQUAL-OPERANDS {: a:n b:n :}
   a 0= if false exit then
   plan a e HELD-TO? plan b e HELD-TO? or ;

\ Adds +COMPUTED of `=` e of form f, else +FIXED of an untyped constant, lowered
\ if classed into a where holding e, or +VALUE-DIGEST of a typed one but a DAY.
: +EQUAL-FIXED ( ^plan n ^form bool ^clause -- )
   {: plan e:n f:^ holds:bool where:^ :} plan TREE {: state :}
   plan e PAIR-STATED? if exit then
   plan e f COMPUTED-OPERAND MATCH nullable
      none OF drop ENDOF
      some OF {: at:n k:^ :} plan e f at k where +COMPUTED exit ENDOF
   ;MATCH
   state e NODE-A@ {: a:n :} state e NODE-B@ {: b:n :}
   state b CONSTANT? if b else a then {: x:n :}
   plan e f PAIR-CLASS {: c:n :} plan e f PAIR-DIGEST {: d:str :}
   plan a UNTYPED? plan b UNTYPED? or if
      plan a b c 0<> holds and where +FIXED-EITHER exit
   then
   c 0= c DAY = or state x CONSTANT? 0= or plan d c x DIGEST-READ? 0= or
   if exit then
   f FIRST-NATIVE {: i:n :}
   plan state e i PAIR-OPERAND f i ARG-FORM WORK-VALUE
   {: k:^ rg:^ m0:n m1:n :}
   plan k c x where +VALUE-DIGEST plan rg m0 m1 END-WORK ;

: +SAME-FIXED ( ^plan n bool ^clause -- )
   {: plan call:n holds:bool where:^ :}
   plan call PAIR-STATED? if exit then
   plan TREE {: state :}
   state call EQUAL-OPERANDS {: a:n b:n :}
   plan a b IRI-PAIR drop NULLABLE:SOME? holds and {: lowered:bool :}
   plan a b lowered where +FIXED-EITHER ;

\ Adds `d(k) IN (` ins `)` for native k's digest d, a condition on k.
: +IN-DIGEST ( ^plan ^binding str ^rel ^clause -- )
   {: plan k:^ d:str ins:^ where:^ :}
   plan NEW-SQL {: v:^ :} plan v k +OPEN-GUARD plan v d k +APPLY-BARE
   v s"  IN (" +SQL v ins +REL v s" )" +SQL v k +CLOSE-GUARD
   plan where v k +STRICT-ON ;

\ Adds `d(k) IN (d(c), ...)` over the members c k's shape holds, if any,
\ each c `$j::type` where the shape keeps it, else in(c).
: +DIGEST-IN ( ^plan ^binding n ^clause -- )
   {: plan k:^ list:n where:^ :}
   k BINDING-DIGEST @ {: d:str :}
   d STR:LEN 0= if exit then
   k BINDING-SHAPE @ {: shape:n :}
   plan shape SHAPE@ SHAPE-IN @ {: f:str :}
   plan NEW-SQL {: ins:^ :}
   list begin dup 0<> while
      {: each:n :}
      plan TREE each NODE-A@ {: c:n :}
      plan k c HOLDS-CONSTANT? if
         ins s" ," +SEP ins d +OPEN-CALL
         plan ins shape plan c NODE-KNOWN +TYPED? 0= if
            plan ins f c +CALL-TERM
         then ins s" )" +SQL
      then plan TREE each NODE-B@
   repeat drop
   ins EMPTY? if exit then
   plan k d ins where +IN-DIGEST ;

\ Adds `d(k) IN (d(x1), ...)` for native k's digest d, members of class c;
\ nothing unless each is a constant and none a float or double.
: +VALUES-DIGEST ( ^plan ^binding n n ^clause -- )
   {: plan k:^ c:n list:n where:^ :}
   k BINDING-DIGEST @ {: d:str :}
   d STR:LEN 0= if exit then
   plan NEW-SQL {: ins:^ :}
   list begin dup 0<> while
      {: each:n :}
      plan TREE each NODE-A@ {: x:n :}
      plan TREE x CONSTANT? 0= if exit then
      plan x FLOATING? if exit then
      ins s" ," +SEP plan ins d c k x +DIGEST-NATIVE
      plan TREE each NODE-B@
   repeat drop
   plan k d ins where +IN-DIGEST ;

\ Whether IN e of form f is not lowered and of a NATIVE-VAR with no key and an
\ ALL-UNTYPED? list, so that +FIXED-IN states its test exactly.
: FIXED-IN? ( ^plan n ^form -- bool )
   {: plan e:n f:^ :} plan TREE {: state :}
   plan state e NODE-B@ ALL-UNTYPED? 0= if false exit then
   plan state e NODE-A@ NATIVE-VAR MATCH nullable
      none OF false exit ENDOF
      some OF ENDOF
   ;MATCH {: k:^ :}
   k BINDING-KEY@ NULLABLE:SOME? if false exit then
   plan e f IN-CLASS 0= ;

\ Adds what a IN constants implies: d(a) IN for a typed list lowered but by day;
\ an untyped one's key match if keyed, else +FIXED-IN unless lowered into a
\ where holding e, d(a) IN; nothing where PAIR-STATED?.
: +IN-FIXED ( ^plan n bool ^clause -- )
   {: plan e:n holds:bool where:^ :}
   plan TREE {: state :}
   plan e PAIR-STATED? if exit then
   state e NODE-B@ {: list:n :}
   plan state e NODE-A@ NATIVE-VAR MATCH nullable
      none OF exit ENDOF
      some OF ENDOF
   ;MATCH {: k:^ :}
   plan list ALL-UNTYPED? 0= if
      plan e IN-CLASS-OF {: c:n :}
      c 0= c DAY = or if exit then
      plan k c list where +VALUES-DIGEST exit
   then
   k BINDING-SHAPE @ {: shape:n :}
   k BINDING-KEY@ MATCH nullable
      none OF ENDOF
      some OF {: key:^ :}
         plan NEW-SQL {: v:^ :}
         plan key shape k BINDING-ALIAS @ list v +KEYED-IN
         plan where v k +STRICT-ON exit
      ENDOF
   ;MATCH
   plan e IN-CLASS-OF 0= holds 0= or if
      plan NEW-SQL {: v:^ :} plan k list v +FIXED-IN
      plan where v k +STRICT-ON
   then plan k list where +DIGEST-IN ;

\ Operand e's native binding where it has a key.
: KEYED-VAR ( ^plan n -- nullable<binding> )
   NATIVE-VAR MATCH nullable
      none OF NULLABLE:NONE ENDOF
      some OF
         dup BINDING-KEY@ NULLABLE:SOME?
         if NULLABLE:SOME else drop NULLABLE:NONE then
      ENDOF
   ;MATCH ;

\ Whether constant c is an IRI with a key in the set of native binding k's
\ key.
: KEYED-IRI? ( ^plan ^binding ^key n -- bool )
   {: plan k:^ key:^ c:n :}
   plan TREE c NODE-K N-IRI <> if false exit then
   plan k BINDING-SHAPE @ c KEY-HOLDS? 0= if false exit then
   plan key KEY-SET @ c KEYS-AMONG s" {}" STR:= 0= ;

\ Whether each member of the list is an IRI and one has a key in the set
\ of native binding k's key.
: KEYED-IRIS? ( ^plan ^binding ^key n -- bool )
   {: plan k:^ key:^ list:n :} plan TREE {: state :}
   false list begin dup 0<> while
      {: any:bool each:n :}
      state each NODE-A@ {: c:n :}
      state c NODE-K N-IRI <> if false exit then
      plan k key c KEYED-IRI? any or state each NODE-B@
   repeat drop ;

\ Appends that native binding k, by its key, holds none of the list's IRIs.
: +KEYED-NOT-IN ( ^plan ^rel ^binding ^key n -- )
   {: plan v:^ k:^ key:^ list:n :}
   v s" (NOT (" +SQL
   plan key k BINDING-SHAPE @ k BINDING-ALIAS @
   list v +KEYED-IN v s" ))" +SQL ;

\ Appends +KEYED-NOT-IN to the plan's out where `a NOT IN (list)` e has a
\ keyed native a and KEYED-IRIS? of the list; answers whether it did.
: KEYED-NOT-IN+ ( ^plan n -- bool )
   {: plan e:n :} plan TREE {: state :}
   state e OP-NOT-IN OP? 0= if false exit then
   state e NODE-B@ {: list:n :}
   plan state e NODE-A@ NATIVE-VAR MATCH nullable
      none OF false ENDOF
      some OF {: k:^ :}
         k BINDING-KEY@ MATCH nullable
            none OF false ENDOF
            some OF {: key:^ :}
               plan k key list KEYED-IRIS? dup if
                  plan plan PLAN-OUT @ k key list +KEYED-NOT-IN
               then
            ENDOF
         ;MATCH
      ENDOF
   ;MATCH ;

\ Appends `k != c` of native binding k, by its key, and IRI c.
: +KEYED-UNEQUAL ( ^plan ^rel ^binding ^key n -- )
   {: plan v:^ k:^ key:^ c:n :}
   v s" (NOT (" +SQL plan v k key c +KEY-TERM v s" ))" +SQL ;

\ Appends +KEYED-UNEQUAL to the plan's out where operand a is keyed native
\ and c a KEYED-IRI? of it; answers whether it did.
: UNEQUAL-SIDE+ ( ^plan n n -- bool )
   {: plan a:n c:n :}
   plan a NATIVE-VAR MATCH nullable
      none OF false ENDOF
      some OF {: k:^ :}
         k BINDING-KEY@ MATCH nullable
            none OF false ENDOF
            some OF {: key:^ :}
               plan k key c KEYED-IRI? dup if
                  plan plan PLAN-OUT @ k key c +KEYED-UNEQUAL
               then
            ENDOF
         ;MATCH
      ENDOF
   ;MATCH ;

\ UNEQUAL-SIDE+ of `a != b` e either way round; answers whether it appended.
: KEYED-UNEQUAL+ ( ^plan n -- bool )
   {: plan e:n :} plan TREE {: state :}
   state e OP-NE OP? 0= if false exit then
   state e NODE-A@ state e NODE-B@ {: a:n b:n :}
   plan a b UNEQUAL-SIDE+ if true exit then
   plan b a UNEQUAL-SIDE+ ;

\ The operator of `b op a` that is `a op b`'s.
: MIRRORED ( str -- str )
   {: op:str :}
   op s" <" STR:= if s" >" exit then
   op s" <=" STR:= if s" >=" exit then
   op s" >" STR:= if s" <" exit then
   op s" >=" STR:= if s" <=" else op then ;

\ Whether digest d is one the store lists in `ordered`.
: ORDERED-DIGEST? ( ^plan str -- bool )
   {: plan d:str :} plan PLAN-STORE @ STORE-ORDERED @ d LISTED? ;

\ Appends `f(x,'op')`, f a function of a float or double literal x and
\ comparison op.
: +EDGE-CALL ( ^plan ^rel str n str -- )
   {: plan v:^ f:str x:n op:str :}
   v f +SQL v s" (" +SQL plan v x +TERM-ARG
   v s" ,'" +SQL v op +SQL v s" ')" +SQL ;

\ Adds `d(k) <= d(x)` of `k op x`, `>=` for op `>` or `>=`: native k's
\ digest d, x a constant of class c, a float or double by its edge.
: +BOUND ( ^plan ^binding n n str ^clause -- )
   {: plan k:^ c:n x:n op:str where:^ :}
   k BINDING-DIGEST @ {: d:str :}
   op s" <" STR:STARTS-WITH? if s"  <= " else s"  >= " then {: test:str :}
   plan NEW-SQL {: v:^ :} plan v k +OPEN-GUARD
   plan v d k +APPLY-BARE v test +SQL
   plan x FLOATING? if
      v d +OPEN-CALL plan v s" sparql.promoted_edge" x op +EDGE-CALL
      v s" )" +SQL
   else plan v d c k x +DIGEST-NATIVE then
   v k +CLOSE-GUARD plan where v k +STRICT-ON ;

\ Adds +BOUND of `k op x` where x is a constant; for `=`, equal true, of
\ both edges where x is a float or double, else none.
: +BOUNDS-OF ( ^plan ^binding n n str bool ^clause -- )
   {: plan k:^ c:n x:n op:str equal:bool where:^ :}
   plan TREE x CONSTANT? 0= if exit then
   equal 0= if plan k c x op where +BOUND exit then
   plan x FLOATING? 0= if exit then
   plan k c x s" >=" where +BOUND plan k c x s" <=" where +BOUND ;

\ Adds the bounds of `=` or ordered e of form f, of a number, instant or time on
\ native k whose digest is ordered: +BOUNDS-OF with k on the left.
: +BOUNDS ( ^plan n ^form ^clause -- )
   {: plan e:n f:^ where:^ :} plan TREE {: state :}
   state e NODE-OP@ {: op:n :}
   plan e f PAIR-CLASS {: c:n :} plan e f PAIR-DIGEST {: d:str :}
   c NUMERIC <> c INSTANT <> and c TIME <> and plan d ORDERED-DIGEST? 0= or
   if exit then
   f FIRST-NATIVE {: i:n :}
   plan state e i PAIR-OPERAND f i ARG-FORM WORK-VALUE
   {: k:^ rg:^ m0:n m1:n :}
   state e NODE-A@ state e NODE-B@ state e TEXT$ {: a:n b:n text:str :}
   op OP-EQ = {: equal:bool :}
   i 0= if plan k c b text equal where +BOUNDS-OF
   else plan k c a text MIRRORED equal where +BOUNDS-OF then
   plan rg m0 m1 END-WORK ;

: +OPERAND-READ ( ^plan n ^clause -- )
   {: plan e:n where:^ :}
   plan e NATIVE-VAR MATCH nullable
      none OF ENDOF
      some OF
         BINDING-SQL @ {: x:^ :} plan where x plan x REL-HASH +CLAUSE-READ
      ENDOF
   ;MATCH ;

\ Whether the call is CONTAINS, STRSTARTS or STRENDS of native texts.
: TEXT-TEST? ( ^plan n ^form -- bool )
   {: plan call:n f:^ :}
   plan TREE call NODE-OP@ OP-CONTAINS OP-STRENDS BETWEEN? 0= if
      false exit
   then
   f 0 ARG-FORM FORM-TEXT@ 0<> f 1 ARG-FORM FORM-TEXT@ 0<> and ;

\ Whether e is native text of a variable: itself, or STR of one with no
\ spread.
: VAR-TEXT? ( ^plan n ^form -- bool )
   {: plan e:n f:^ :} plan TREE {: state :}
   f FORM-TEXT@ 1 <> if false exit then
   state e VARIABLE? if true exit then
   state e NODE-K N-CALL <> if false exit then
   state e OP-STR OP? 0= if false exit then
   state state e 0 ARGUMENT@ VARIABLE?
   f 0 ARG-FORM FORM-ROOTS @ NULLABLE:SOME? 0= and ;

\ Whether it is REGEX of a VAR-TEXT? and literals, the pattern ASCII.
: REGEX-TEST? ( ^plan n ^form -- bool )
   {: plan call:n f:^ :} plan TREE {: state :}
   state call OP-REGEX OP? 0= if false exit then
   plan state call 0 ARGUMENT@ f 0 ARG-FORM VAR-TEXT? 0= if false exit then
   state call 1 ARGUMENT@ {: p:n :}
   plan p LITERAL-CLASS TEXTUAL <> if false exit then
   state call CALL-COUNT 3 = if
      plan state call 2 ARGUMENT@ LITERAL-CLASS TEXTUAL <> if false exit then
   then
   state p TEXT$ STR:ASCII? ;

\ Whether the call of form f is a text or regex test written on its first
\ argument's column itself, so NULL where the column is.
: PATTERN-TEST? ( ^plan n ^form -- bool )
   {: plan call:n f:^ :}
   plan call f TEXT-TEST? plan call f REGEX-TEST? or
   dup if drop f 0 ARG-FORM LEAF? then ;

\ Whether the call of form f is sameTerm of IRIs of one root.
: SAME-IRIS? ( ^plan n ^form -- bool )
   {: plan call:n f:^ :}
   plan TREE call OP-SAMETERM OP? 0= if false exit then
   f 0 ARG-FORM FORM-SHAPE@ {: x:n :} f 1 ARG-FORM FORM-SHAPE@ {: y:n :}
   plan x y ONE-ROOT? if plan x IRIS? else false then ;

\ The operands whose column call or comparison e of form f drops a NULL of, 0
\ for none: IN's left only, as `1 IN (1, NULL)` holds; a DAY compares a call.
: COMPARED ( ^plan n ^form bool -- n n )
   {: plan e:n f:^ call:bool :} plan TREE {: state :}
   call if
      plan e f PATTERN-TEST? if state state e NODE-A@ NODE-A@ 0 exit then
      plan e f SAME-IRIS? if state e 0 ARGUMENT@ state e 1 ARGUMENT@ exit then
      0 0 exit
   then
   state e IN? if
      plan e f IN-CLASS dup 0= swap DAY = or
      if 0 0 else state e NODE-A@ 0 then exit
   then
   plan e f PAIR-CLASS dup 0= swap DAY = or
   if 0 0 else state e NODE-A@ state e NODE-B@ then ;

\ COMPARED e, or e alone for a native boolean variable. By e's form held;
\ for none, by one made here, only for a call or comparison, and dropped after.
: COMPARED-OF ( ^plan n nullable<form> -- n n )
   {: plan e:n held :} plan TREE {: state :}
   plan e BOOLEAN-VAR NULLABLE:SOME? if e 0 exit then
   state e NODE-K {: kind:n :}
   kind N-CALL = {: call:bool :}
   call 0= if
      kind N-BINARY <> if 0 0 exit then
      state e NODE-OP@ OP-EQ OP-NOT-IN BETWEEN? 0= if 0 0 exit then
   then
   held MATCH nullable
      none OF
         plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
         plan e plan e FORM-OF call COMPARED work mark ARENA:CUT
      ENDOF
      some OF {: f:^ :} plan e f call COMPARED ENDOF
   ;MATCH ;

\ Reads the columns COMPARED-OF finds in e of form f.
: +COMPARED ( ^plan n ^form ^clause -- )
   {: plan e:n f:^ where:^ :}
   plan e f NULLABLE:SOME COMPARED-OF {: a:n b:n :}
   a 0<> if plan a where +OPERAND-READ then
   b 0<> if plan b where +OPERAND-READ then ;

\ Whether operand o is native and its column the rel x, whose digest is h.
: COLUMN-IS? ( ^plan n ^rel n -- bool )
   {: plan o:n x:^ h:n :}
   o 0= if false exit then
   plan o NATIVE-VAR MATCH nullable
      none OF false exit ENDOF
      some OF ENDOF
   ;MATCH {: b:^ :}
   b BINDING-SQL @ {: y:^ :}
   y x = if true exit then
   plan y REL-HASH h <> if false exit then
   plan PLAN-CURSORS @ y x REL= ;

\ Whether test e reads the column x, whose digest is h: either conjunct of
\ `&&` does, both arms of `||` do, or COMPARED-OF's operand is it.
: READS-COLUMN? ( ^plan n ^rel n -- bool )
   {: plan e:n x:^ h:n :}
   plan TREE {: state :}
   state e OP-AND OP? if
      plan state e NODE-A@ x h RECURSE if true exit then
      plan state e NODE-B@ x h RECURSE exit
   then
   state e OP-OR OP? if
      plan state e NODE-B@ x h RECURSE 0= if false exit then
      plan state e NODE-A@ x h RECURSE exit
   then
   plan e NULLABLE:NONE COMPARED-OF {: a:n b:n :}
   plan a x h COLUMN-IS? if true exit then
   plan b x h COLUMN-IS? ;

\ Reads operand o's column where test e reads it.
: +READ-WHERE ( ^plan n n ^clause -- )
   {: plan e:n o:n where:^ :}
   o 0= if exit then
   plan o NATIVE-VAR MATCH nullable
      none OF exit ENDOF
      some OF ENDOF
   ;MATCH {: b:^ :}
   b BINDING-SQL @ {: x:^ :} plan x REL-HASH {: h:n :}
   plan e x h READS-COLUMN? if plan where x h +CLAUSE-READ then ;

\ Reads each column the `||` e reads. Its right arm reads each, so the
\ columns tried are the operands COMPARED-OF finds in t, from e down either
\ conjunct of `&&` and the right arm of `||`.
: +EITHER-READS ( ^plan n n ^clause -- )
   {: plan e:n t:n where:^ :}
   plan TREE {: state :}
   state t OP-AND OP? if
      plan e state t NODE-A@ where RECURSE
      plan e state t NODE-B@ where RECURSE exit
   then
   state t OP-OR OP? if plan e state t NODE-B@ where RECURSE exit then
   plan t NULLABLE:NONE COMPARED-OF {: a:n b:n :}
   plan e a where +READ-WHERE plan e b where +READ-WHERE ;

\ Whether PARSE marked node n repeated.
: REPEATED? ( ^syntax n -- bool ) NODE-FLAGS@ F-REPEATED and 0<> ;

\ Adds what +CONJUNCTS's conjuncts imply; reads, for a WHERE holding them, adds
\ their `||` conjuncts' column reads too, which drop those columns' null tests.
: +IMPLIED ( ^plan n bool bool ^clause -- )
   {: plan e:n volatile:bool reads:bool where:^ :}
   plan TREE {: state :}
   state e REPEATED? if exit then
   state e OP-AND OP? if
      plan state e NODE-A@ volatile reads where RECURSE
      plan state e NODE-B@ volatile reads where RECURSE exit
   then
   state e VOLATILE? volatile xor if exit then
   state e OP-OR OP? if
      reads if plan e e where +EITHER-READS then exit
   then
   state e NODE-OP@ {: op:n :}
   state e NODE-K N-BINARY = op OP-EQ = op OP-LT OP-GE BETWEEN? or and if
      plan WORK-ARENA {: work:^ :} work ARENA:MARK {: m0:n :}
      plan e FORM-OF {: f:^ :} work ARENA:MARK {: m1:n :}
      plan e f where +BOUNDS
      op OP-EQ = if plan e f reads where +EQUAL-FIXED then
      plan m0 m1 DROP-FORMS exit
   then
   state e OP-IN OP? if plan e reads where +IN-FIXED exit then
   state e NODE-K N-CALL <> if exit then
   state e OP-SAMETERM OP? if plan e reads where +SAME-FIXED then ;

\ Whether node n, evaluated in place, makes a call whose value can outgrow its
\ arguments; its query's aggregate calls are columns of the grouped SELECT.
: BUILT? ( ^syntax n -- bool ) NODE-FLAGS@ F-BUILDS and 0<> ;

\ Whether e has a NATIVE-VAR binding and c is an UNTYPED? constant.
: FIXED-PAIR? ( ^plan n n -- bool )
   {: plan e:n c:n :}
   plan c UNTYPED? 0= if false exit then
   plan e NATIVE-VAR NULLABLE:SOME? ;

\ Whether e has a NATIVE-VAR binding whose key fits UNTYPED? constant c.
: KEYED-PAIR? ( ^plan n n -- bool )
   {: plan e:n c:n :}
   plan c UNTYPED? 0= if false exit then
   plan e NATIVE-VAR MATCH nullable
      none OF false ENDOF
      some OF {: k:^ :} plan k c KEY-FITS? ENDOF
   ;MATCH ;

\ Whether e of form f is stated exactly: PAIR-STATED?, an `=`, sameTerm or IN
\ implying a key match, an unlowered `=` of a FIXED-PAIR?, or a FIXED-IN? IN.
: EXACT-FIXED? ( ^plan n ^form -- bool )
   {: plan e:n f:^ :} plan TREE {: state :}
   plan e PAIR-STATED? if true exit then
   state e OP-IN OP? if
      plan e f FIXED-IN? if true exit then
      plan state e NODE-B@ ALL-UNTYPED? 0= if false exit then
      plan state e NODE-A@ KEYED-VAR NULLABLE:SOME? exit
   then
   state e EQUAL-OPERANDS {: a:n b:n :}
   a 0= if false exit then
   plan a b KEYED-PAIR? plan b a KEYED-PAIR? or if true exit then
   state e OP-EQ OP? 0= if false exit then
   plan e f PAIR-CLASS 0<> if false exit then
   plan a b FIXED-PAIR? plan b a FIXED-PAIR? or ;

\ TEST-ROW of conjunct e where e is a probe (a whole NOT EXISTS) or holds an
\ EXISTS call but is no whole EXISTS, else 0; and whether a probe.
: CONJUNCT-ROW ( ^plan n -- n bool )
   {: plan e:n :} plan TREE {: state :}
   state e WHOLE-EXISTS {: x:n probe:bool :}
   x 0<> probe 0= and if 0 false exit then
   x 0= if
      false state e [: EXISTS-LEAF ;] WALK 0= if 0 false exit then
   then plan e TEST-ROW probe ;

: +CONJUNCT ( ^plan n nullable<form> -- )
   {: plan e:n f :}
   plan PLAN-OUT @ s"  AND " +SEP
   plan PLAN-CONJUNCT @ {: was:n :} e plan PLAN-CONJUNCT !
   plan e f SQL-TEST was plan PLAN-CONJUNCT ! ;

\ Appends test e's volatile conjuncts, or its others, and adds their reads to
\ where; an `||` stays unformed, as forming it drops arms its test forms again.
: +CONJUNCTS ( ^plan n bool ^clause -- )
   {: plan e:n volatile:bool where:^ :}
   plan TREE {: state :}
   state e REPEATED? if exit then
   state e OP-AND OP? if
      plan state e NODE-A@ volatile where RECURSE
      plan state e NODE-B@ volatile where RECURSE exit
   then
   state e VOLATILE? volatile xor if exit then
   state e OP-OR OP? if plan e NULLABLE:NONE +CONJUNCT exit then
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: m0:n :}
   plan e FORM-OF {: f:^ :} work ARENA:MARK {: m1:n :}
   plan e f EXACT-FIXED? 0= if
      plan e f COMPUTED-OPERAND nip NULLABLE:SOME? 0=
      if plan e f NULLABLE:SOME +CONJUNCT then
   then
   plan e f where +COMPARED plan m0 m1 DROP-FORMS ;

\ Adds the test of e's volatile conjuncts, or of its others, then the
\ equalities they imply.
: +TEST ( ^plan ^VEC:vector<binding> n bool ^clause -- )
   {: plan scope:^ e:n volatile:bool where:^ :}
   plan PLAN-SCOPE @ {: outer :}
   plan PLAN-OUT @ {: out:^ :}
   plan NEW-SQL {: v:^ :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan WORK-AL plan scope SEEN NULLABLE:SOME plan PLAN-SCOPE !
   v plan PLAN-OUT !
   plan e volatile where +CONJUNCTS out plan PLAN-OUT !
   volatile if plan where v +FRESH else
      v SUBPLAN? dup if drop plan scope e true SCREEN-READS then
      {: exact:bool :}
      plan where v true exact +TESTED
   then
   plan e volatile true where +IMPLIED outer plan PLAN-SCOPE !
   work mark ARENA:CUT ;

\ Adds to where the FILTER's volatile conjuncts, or its others.
: +FILTER ( ^plan ^VEC:vector<binding> n bool ^clause -- )
   {: plan scope:^ filter:n volatile:bool where:^ :}
   plan TREE filter NODE-A@ {: e:n :}
   plan TREE e REPEATED? if exit then
   plan scope e volatile where +TEST ;

\ Adds conjunct e, of row and probe, to where as a condition of its own after
\ the test PLAN-OUT holds where +CONJUNCTS writes it, a plain one where it
\ writes no EXISTS subquery; both of CONDITION-EXACT exact. Whether either
\ piece it wrote holds a SubPlan.
: +ROW-CONJUNCT ( ^plan n ^clause n bool bool -- bool )
   {: plan e:n where:^ row:n probe:bool exact:bool :}
   plan PLAN-OUT @ {: out:^ :}
   plan NEW-SQL {: v:^ :} v plan PLAN-OUT !
   plan PLAN-SUBPLANS @ {: had:n :}
   plan e false where +CONJUNCTS out plan PLAN-OUT !
   v EMPTY? if false exit then
   out SUBPLAN? v SUBPLAN? or {: wrote:bool :}
   plan where out true exact +TESTED
   plan PLAN-SUBPLANS @ had <> if plan where v row probe exact +ROW-CONDITION
   else plan where v true exact +TESTED then
   plan NEW-SQL plan PLAN-OUT ! wrote ;

\ As +CONJUNCTS of e's conjuncts not volatile, but adds one with a
\ CONJUNCT-ROW to where as a condition of its own, in order. Whether a piece
\ it wrote into where, not PLAN-OUT, holds a SubPlan.
: +ROW-CONJUNCTS ( ^plan n ^clause bool -- bool )
   {: plan e:n where:^ exact:bool :}
   plan TREE {: state :}
   state e REPEATED? if false exit then
   state e OP-AND OP? if
      plan state e NODE-A@ where exact RECURSE
      plan state e NODE-B@ where exact RECURSE or exit
   then
   plan e CONJUNCT-ROW {: row:n probe:bool :}
   row 0<> if plan e where row probe exact +ROW-CONJUNCT exit then
   plan e false where +CONJUNCTS false ;

\ +TEST of e's conjuncts not volatile where an EXISTS call was read, as only
\ then may one have a row: +ROW-CONJUNCTS lists them; e's reads are marked
\ only where a piece written holds a SubPlan.
: +ROW-TEST ( ^plan ^VEC:vector<binding> n ^clause -- )
   {: plan scope:^ e:n where:^ :}
   plan PLAN-SCOPE @ {: outer :}
   plan PLAN-OUT @ {: out:^ :}
   plan NEW-SQL {: v:^ :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan WORK-AL plan scope SEEN NULLABLE:SOME plan PLAN-SCOPE !
   v plan PLAN-OUT !
   plan scope e false SCREEN-READS {: exact:bool :}
   plan e where exact +ROW-CONJUNCTS plan PLAN-OUT @ {: wrote:bool t:^ :}
   wrote t SUBPLAN? or if plan scope e true SCREEN-READS drop then
   out plan PLAN-OUT !
   plan where t true exact +TESTED
   plan e false true where +IMPLIED outer plan PLAN-SCOPE !
   work mark ARENA:CUT ;

\ +FILTER of the FILTER's conjuncts not volatile, by +ROW-TEST.
: +ROW-FILTER ( ^plan ^VEC:vector<binding> n ^clause -- )
   {: plan scope:^ filter:n where:^ :}
   plan TREE filter NODE-A@ {: e:n :}
   plan TREE e REPEATED? if exit then
   plan scope e where +ROW-TEST ;

\ Adds to where, in a volatile EXISTS, a true test of the enclosing row that
\ PostgreSQL does not fold, so the sub-select holding it reruns for each row.
: +ENCLOSING ( ^plan ^clause -- )
   {: plan where:^ :}
   plan PLAN-ROW @ {: row:str :}
   row STR:LEN 0= if exit then
   plan NEW-SQL {: v:^ :}
   v s" num_nulls(" +SQL v row +SQL v s" .*)>=0" +SQL
   plan where v +CONDITION ;

\ Adds to where the FILTERs' conjuncts on the scope that call nothing volatile;
\ given row, the alias of the one table binding the scope, the volatile ones.
: +FILTERS ( ^plan ^VEC:vector<binding> nullable<VEC:vector<n>> str ^clause
      -- )
   {: plan scope:^ filters row:str where:^ :}
   row STR:LEN 0<> {: volatile:bool :}
   plan PLAN-ROW @ {: enclosing:str :}
   volatile if plan where +ENCLOSING row plan PLAN-ROW ! then
   filters MATCH nullable
      none OF ENDOF
      some OF {: fs:^ :}
         plan PLAN-TESTING @ MATCH nullable
            none OF NULLABLE:NONE ENDOF
            some OF FINDER-LIST @ NULLABLE:SOME ENDOF
         ;MATCH {: held :}
         plan plan PLAN-TESTING @ END-FINDER
         plan scope scope VEC:COUNT LIST-FINDER plan PLAN-TESTING !
         fs VEC:COUNT 0<> if
            volatile 0= plan PLAN-EXISTS @ and if
               fs VEC:COUNT 0 ?do
                  plan scope fs i VEC:AT @ where +ROW-FILTER
               loop
            else
               fs VEC:COUNT 0 ?do
                  plan scope fs i VEC:AT @ volatile where +FILTER
               loop
            then
         then
         plan plan PLAN-TESTING @ END-FINDER
         held MATCH nullable
            none OF NULLABLE:NONE ENDOF
            some OF {: bs:^ :} plan bs bs VEC:COUNT LIST-FINDER ENDOF
         ;MATCH plan PLAN-TESTING !
      ENDOF
   ;MATCH enclosing plan PLAN-ROW ! ;

\ Adds to where what the FILTERs' conjuncts that call nothing volatile imply
\ on the scope, but not the conjuncts nor their reads: a branch an
\ OPTIONAL's FILTERs test once keeps each, which cuts its rows before its
\ join even on an earlier pattern's column, and its null tests.
: +IMPLIED-FILTERS ( ^plan ^VEC:vector<binding> nullable<VEC:vector<n>>
      ^clause -- )
   {: plan scope:^ filters where:^ :}
   filters MATCH nullable none OF exit ENDOF some OF ENDOF ;MATCH
   {: fs:^ :}
   plan PLAN-SCOPE @ {: outer :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan WORK-AL plan scope SEEN NULLABLE:SOME plan PLAN-SCOPE !
   fs VEC:COUNT 0 ?do
      plan plan TREE fs i VEC:AT @ NODE-A@ false false where +IMPLIED
   loop outer plan PLAN-SCOPE ! work mark ARENA:CUT ;

: ANY-VOLATILE? ( ^syntax nullable<VEC:vector<n>> -- bool )
   {: state list :}
   list MATCH nullable none OF false exit ENDOF some OF ENDOF ;MATCH
   {: filters:^ :}
   filters VEC:COUNT 0 ?do
      state state filters i VEC:AT @ NODE-A@ VOLATILE?
      if true unloop exit then
   loop false ;

\ Whether a volatile FILTER tests the OPTIONAL's pairs as one table, its group
\ no empty one, which leaves each solution as it is.
: TESTS-PAIRS? ( ^plan ^item -- bool )
   {: plan it:^ :}
   plan TREE {: state :}
   state it ITEM-FILTERS @ ANY-VOLATILE? 0= if false exit then
   state state state it ITEM-NODE @ NODE-A@ NODE-A@ PATTERNS-LENGTH 0<> ;

;package
