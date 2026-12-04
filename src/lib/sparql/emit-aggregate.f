\ Grouping: aggregates, ORDER BY keys, GROUP_CONCAT, HAVING and group
\ keys.
\
\ A query that GROUP BY or an aggregate groups reads its groups, a derived
\ table grouped on its keys' anchors, native where native, whose columns
\ hold the aggregates and whose HAVING holds its conditions. An
\ aggregate is a value its readers take in its shape where the store has
\ one: COUNT a numeric count in the number root; MIN and MAX without
\ DISTINCT of a variable bound always to a column of a numeric shape
\ holding xsd:integer and xsd:decimal, a text shape holding xsd:string or
\ an instant shape, the column's min or max, text compared COLLATE "C";
\ SAMPLE without DISTINCT of a variable bound to one shape any_value of
\ its column; GROUP_CONCAT its text in the string root. SUM and AVG
\ without DISTINCT of a variable bound always to a numeric column are
\ sparql.number of its sum and of that over the count, in SPARQL's
\ datatype, an integer 0 for no solution. Any other goes through its
\ runtime aggregate, or any_value for SAMPLE, DISTINCT always, which
\ holds one term or one running total per group, DISTINCT dropping
\ duplicates of sparql.normalize of the operand. GROUP_CONCAT is
\ string_agg beside sparql.concat_bound, which raises past its share of
\ the byte limit. A query with a GROUP_CONCAT groups a derived table of
\ its solutions whose columns hold every GROUP_CONCAT's operand, each of
\ its ORDER BY keys and every group key, each a value in its form, which
\ the aggregates, the GROUP BY and the grouped SELECT read: each is
\ evaluated once, so a volatile key or operand gives one value to every
\ reader. A GROUP_CONCAT DISTINCT reads a derived table above that one
\ whose row_number over its group's keys and its value, sparql.normalize
\ of a term, in ORDER BY's order, keeps each value's first row:
\ string_agg's DISTINCT compares value text, merging "a" with "a"@en.
\ GROUP_CONCAT's string_agg is ordered, by its ORDER BY or 1, so
\ PostgreSQL never hashes its grouping: that text grows with each row,
\ and a hashed grouping checks work_mem only when it makes a group. A
\ native aggregate, too, holds one value or a total no larger than its
\ inputs.

require src/lib/sparql/store.f
require src/lib/sparql/syntax.f
require src/lib/vector.f
require src/lib/sparql/expression.f
require src/lib/sparql/validate.f
require src/lib/sparql/statement.f
require src/lib/sparql/emit-plan.f
require src/lib/sparql/emit-parameter.f
require src/lib/sparql/emit-binding.f
require src/lib/sparql/emit-table.f
require src/lib/sparql/emit-filter.f
require src/lib/sparql/emit-narrow.f
require src/lib/sparql/emit-arms.f
require src/lib/sparql/emit-alias.f
require src/lib/sparql/emit-expression.f

package SPARQL
private

\ Appends `ROW(...)` of the anchors of the relation's named variables: a
\ blank node or a path's middle variable is no part of a solution.
: +ROW ( ^plan ^rel ^relation -- )
   {: plan v:^ r:^ :}
   r RELATION-BINDINGS @ {: bs:^ :}
   plan PLAN-VARIABLES @ {: vars:^ :}
   v s" ROW(" +SQL
   false bs VEC:COUNT 0 ?do
      bs i VEC:AT {: b:^ :}
      vars b BINDING-VAR @ VEC:AT NAME-KEY @ 0 > if
         if v s" ," +SQL then v b +BINDING true
      then
   loop drop v s" )" +SQL ;

\ Appends COUNT's operand: `*`, the named variables' row for DISTINCT *, a
\ bound variable's anchor, native when native, else the expression's term.
: +COUNTED ( ^plan ^rel ^relation n -- )
   {: plan v:^ r:^ call:n :}
   plan TREE {: state :}
   state call NODE-FLAGS@ {: flags:n :}
   flags F-STAR and 0<> if
      flags F-DISTINCT and 0= if v s" *" +SQL exit then
      plan v r +ROW exit
   then
   state state call NODE-A@ NODE-A@ {: e:n :}
   r RELATION-BINDINGS @ {: bs:^ :}
   state e NODE-K N-VAR = if
      bs plan e VAR FIND-VAR {: k:n :}
      k -1 > if v bs k VEC:AT +BINDING exit then
   then plan v r e +EXPRESSION ;

\ Appends GROUP_CONCAT's SEPARATOR, the literal node, or zero for its
\ default, a space.
: +SEPARATOR ( ^plan ^rel n -- )
   {: plan v:^ sep:n :}
   sep 0= if plan v s"  " +TEXT-ARG exit then
   plan v plan TREE sep TEXT$ +TEXT-ARG ;

\ The binding in r of node e, a variable r binds.
: VAR-BINDING ( ^plan ^relation n -- ^binding )
   {: plan r:^ e:n :}
   r RELATION-BINDINGS @ {: bs:^ :}
   bs bs plan e VAR FIND-VAR VEC:AT ;

\ The shape of r's binding of node e, a variable r binds always or maybe,
\ else -1.
: VAR-SHAPE ( ^plan ^relation n -- n )
   {: plan r:^ e:n :}
   plan e FOUND-VAR {: var:n :}
   var 0< if -1 exit then
   r RELATION-BINDINGS @ {: bs:^ :}
   bs var FIND-VAR {: k:n :}
   k 0< if -1 exit then
   bs k VEC:AT BINDING-SHAPE @ ;

\ The shape of r's binding of node e, a variable r binds always, else -1.
: BOUND-SHAPE ( ^plan ^relation n -- n )
   {: plan r:^ e:n :}
   plan r e BOUND? 0= if -1 exit then plan r e VAR-SHAPE ;

\ Appends the value of the call's operand in r.
: +OPERAND ( ^plan ^rel ^relation n -- )
   {: plan v:^ r:^ call:n :}
   plan TREE {: state :}
   v plan r state state call NODE-A@ NODE-A@ VAR-BINDING +BINDING ;

\ The numeric shape SUM or AVG without DISTINCT reads natively over r,
\ else -1.
: NATIVE-SHAPE ( ^plan ^relation n -- n )
   {: plan r:^ call:n :}
   plan TREE {: state :}
   state call NODE-FLAGS@ F-DISTINCT and 0<> if -1 exit then
   state call s" SUM AVG" CALL-IN? 0= if -1 exit then
   plan r state state call NODE-A@ NODE-A@ BOUND-SHAPE {: k:n :}
   k 0< if -1 exit then
   plan k NUMBERS? if k else -1 then ;

\ The shape of MIN's or MAX's value without DISTINCT over r: its operand's
\ where r binds it always to numbers, strings or instants; else GENERIC.
\ PostgreSQL has no min of booleans, and an IRI column does not sort as
\ sparql.order does.
: EXTREME-SHAPE ( ^plan ^relation n -- n )
   {: plan r:^ call:n :}
   plan TREE {: state :}
   state call NODE-FLAGS@ F-DISTINCT and 0<> if GENERIC exit then
   plan r state state call NODE-A@ NODE-A@ BOUND-SHAPE {: k:n :}
   k 0< if GENERIC exit then
   plan k NUMBERS? plan k STRINGS? or plan k INSTANTS? or
   if k else GENERIC then ;

\ The shape of SAMPLE's value without DISTINCT over r: its operand's
\ where r binds it to one store shape, else GENERIC.
: SAMPLE-SHAPE ( ^plan ^relation n -- n )
   {: plan r:^ call:n :}
   plan TREE {: state :}
   state call NODE-FLAGS@ F-DISTINCT and 0<> if GENERIC exit then
   state state call NODE-A@ NODE-A@ {: e:n :}
   plan r e VAR-SHAPE {: k:n :}
   k 0< if GENERIC exit then
   plan r e VAR-BINDING BINDING-SPREAD @ NULL-PTR <>
   if GENERIC else k then ;

\ The shape of the call's value over r: COUNT's the number root,
\ GROUP_CONCAT's the string root, MIN's, MAX's and SAMPLE's their
\ operand's; GENERIC for a term.
: CALL-SHAPE ( ^plan ^relation n -- n )
   {: plan r:^ call:n :}
   plan TREE {: state :}
   state call s" COUNT" CALL-IS? if plan NUMBER-ROOT exit then
   state call s" GROUP_CONCAT" CALL-IS? if plan STRING-ROOT exit then
   state call s" MIN MAX" CALL-IN? if plan r call EXTREME-SHAPE exit then
   state call s" SAMPLE" CALL-IS? if plan r call SAMPLE-SHAPE exit then
   GENERIC ;

\ SUM over column c: its datatype decimal where a value has a fractional
\ digit, else integer, and 0 for none.
: SUM-SQL ( ^plan ^rel -- ^rel )
   {: plan c:^ :}
   plan NEW-SQL {: v:^ :}
   v s" sparql.number(coalesce(" +SQL v s" sum" c +APPLY
   v s" ,0),CASE WHEN max(" +SQL v s" min_scale" c +APPLY
   v s" )>0 THEN 'decimal' ELSE 'integer' END)" +SQL v ;

\ AVG over column c as sparql.avg answers it: unbound where the sum's text
\ passes sparql.numeric's 16,383 bytes, an integer 0 for no value.
: AVG-SQL ( ^plan ^rel -- ^rel )
   {: plan c:^ :}
   plan NEW-SQL {: cnt:^ :} cnt s" count" c +APPLY
   plan NEW-SQL {: total:^ :} total s" sum" c +APPLY
   plan NEW-SQL {: v:^ :}
   v s" sparql.number(CASE WHEN " +SQL v cnt +SPLICE
   v s" =0 THEN 0 WHEN octet_length(" +SQL
   v s" sparql.format_decimal" total +APPLY
   v s" )<=16383 THEN " +SQL v s" trim_scale" total +APPLY
   v s" /" +SQL v cnt +SPLICE v s"  END,CASE WHEN " +SQL v cnt +SPLICE
   v s" =0 THEN 'integer' ELSE 'decimal' END)" +SQL v ;

\ The call's min or max of column c of shape k, text by code point.
: EXTREME-SQL ( ^plan n n ^rel -- ^rel )
   {: plan call:n k:n c:^ :}
   plan NEW-SQL {: v:^ :}
   plan TREE call s" MIN" CALL-IS? {: least:bool :}
   least if v s" min(" +SQL else v s" max(" +SQL then
   v c +SPLICE
   plan k STRINGS? if v s\"  COLLATE \"C\"" +SQL then
   v s" )" +SQL v ;

\ The call over column c of shape k: SUM's and AVG's term, MIN's and MAX's
\ value.
: NATIVE-SQL ( ^plan n n ^rel -- ^rel )
   {: plan call:n k:n c:^ :}
   plan TREE {: state :}
   state call s" SUM" CALL-IS? if plan c SUM-SQL exit then
   state call s" AVG" CALL-IS? if plan c AVG-SQL exit then
   plan call k c EXTREME-SQL ;

\ Whether m is an ORDER BY condition whose expression seen does not
\ hold; that expression joins seen.
: NEW-KEY? ( ^plan ^VEC:vector<hashed> n -- bool )
   {: plan seen:^ m:n :}
   plan TREE {: state :}
   state m NODE-K N-ORDER <> if false exit then
   plan seen state m NODE-A@ SEEN? 0= ;

\ The shape of e's value over r: a variable's binding's in r, else
\ VALUE-SHAPE's in r's scope over the substitution.
: SHAPE-OVER ( ^plan ^relation n -- n )
   {: plan r:^ e:n :}
   plan TREE e VARIABLE? if plan r e VAR-SHAPE exit then
   plan PLAN-SCOPE @ {: outer:^ :}
   plan AL plan r RELATION-BINDINGS @ SEEN plan PLAN-SCOPE !
   plan e VALUE-SHAPE outer plan PLAN-SCOPE ! ;

\ Appends e's value over r: a variable's binding in r, else VALUE-OF's in
\ r's scope over the substitution.
: +VALUE-OVER ( ^plan ^rel ^relation n -- )
   {: plan v:^ r:^ e:n :}
   plan TREE e VARIABLE? if v plan r e VAR-BINDING +BINDING exit then
   plan PLAN-SCOPE @ {: outer:^ :}
   v REL-TEXTS @ TEXTS-AL @ plan r RELATION-BINDINGS @ SEEN
   plan PLAN-SCOPE ! v plan e VALUE-OF +BINDING outer plan PLAN-SCOPE ! ;

\ The form of e's value over r in a column of CONCAT-ROWS: its store
\ shape, else GENERIC, its term.
: FORM-OVER ( ^plan ^relation n -- n )
   {: plan r:^ e:n :}
   plan r e SHAPE-OVER {: k:n :} k 0< if GENERIC else k then ;

\ e's value over r in its FORM-OVER form.
: FORM-SQL ( ^plan ^relation n -- ^rel )
   {: plan r:^ e:n :}
   plan r e FORM-OVER 0< if plan r e EXPRESSION-SQL exit then
   plan NEW-SQL {: v:^ :} plan v r e +VALUE-OVER v ;

\ The shape of ORDER BY condition m's value over r, else -1: one whose
\ +ORDER-TERM key orders as sparql.order orders the value's terms.
: ORDER-SHAPE ( ^plan ^relation n -- n )
   {: plan r:^ m:n :}
   plan r plan TREE m NODE-A@ SHAPE-OVER {: k:n :}
   k 0< if -1 exit then
   plan k NUMBERS? plan k STRINGS? or plan k INSTANTS? or plan k IRIS? or
   if k else -1 then ;

\ The spread of r's binding of variable node e, else NULL-PTR.
: VAR-SPREAD ( ^plan ^relation n -- ^spread )
   {: plan r:^ e:n :}
   plan e FOUND-VAR {: var:n :}
   var 0< if NULL-PTR exit then
   r RELATION-BINDINGS @ {: bs:^ :}
   bs var FIND-VAR {: k:n :}
   k 0< if NULL-PTR exit then
   bs k VEC:AT BINDING-SPREAD @ ;

\ The spread of e's value over r, else NULL-PTR: a variable's binding's in
\ r, else VALUE-OF's in r's scope over the substitution.
: SPREAD-OVER ( ^plan ^rel ^relation n -- ^spread )
   {: plan v:^ r:^ e:n :}
   plan TREE e VARIABLE? if plan r e VAR-SPREAD exit then
   plan PLAN-SCOPE @ {: outer:^ :}
   v REL-TEXTS @ TEXTS-AL @ plan r RELATION-BINDINGS @ SEEN
   plan PLAN-SCOPE !
   plan e VALUE-SPREAD? if plan e VALUE-OF BINDING-SPREAD @
   else NULL-PTR then outer plan PLAN-SCOPE ! ;

\ Appends `(t)->>'name'`, t part p's term.
: +PART-FIELD ( ^plan ^rel ^spread-part str str -- )
   {: plan v:^ p:^ alias:str name:str :}
   v s" (" +SQL plan v p alias +PART-TERM
   v s" )->>'" +SQL v name +SQL v s" '" +SQL ;

\ Appends sparql.order of part p's term.
: +TERM-KEY ( ^plan ^rel ^spread-part str -- )
   {: plan v:^ p:^ alias:str :}
   v s" sparql.order(" +SQL plan v p alias +PART-TERM v s" )" +SQL ;

\ Appends IRI part p's key.
: +IRI-KEY ( ^plan ^rel ^spread-part str -- )
   {: plan v:^ p:^ alias:str :}
   v s" ROW(2,NULL," +SQL plan v p alias s" value" +PART-FIELD
   v s" ,NULL,NULL)::sparql.order_key" +SQL ;

\ Appends string part p's key, its column the lexical form.
: +STRING-KEY ( ^plan ^rel ^spread-part str -- )
   {: plan v:^ p:^ alias:str :}
   v s" ROW(7,NULL," +SQL v p alias +PART-UNDER
   v s" ,lower((" +SQL plan v p alias s" xml:lang" +PART-FIELD
   v s\" ) COLLATE \"C\")," +SQL plan v p alias s" datatype" +PART-FIELD
   v s" )::sparql.order_key" +SQL ;

\ Appends literal part p's key, its value head, its column, then tail.
: +LITERAL-KEY ( ^plan ^rel ^spread-part str str str -- )
   {: plan v:^ p:^ alias:str head:str tail:str :}
   v s" ROW(" +SQL v head +SQL v p alias +PART-UNDER v tail +SQL
   v s" ," +SQL plan v p alias s" value" +PART-FIELD
   v s" ,NULL," +SQL plan v p alias s" datatype" +PART-FIELD
   v s" )::sparql.order_key" +SQL ;

\ Appends part p's ORDER BY key: sparql.order of its term, built from its
\ column where the store's promise for its shape's class makes the two
\ equal: IRIs, numbers, booleans, instants and strings.
: +PART-KEY ( ^plan ^rel ^spread-part str -- )
   {: plan v:^ p:^ alias:str :}
   p SPREAD-PART-SHAPE @ {: x:n :}
   x 0< if plan v p alias +TERM-KEY exit then
   plan x IRIS? if plan v p alias +IRI-KEY exit then
   plan x STRINGS? if plan v p alias +STRING-KEY exit then
   plan v p alias
   plan x NUMBERS? if s" 3," s" " +LITERAL-KEY exit then
   plan x BOOLEANS? if s" 4,(" s" )::integer" +LITERAL-KEY exit then
   plan x INSTANTS? if
      s" 5,extract(epoch FROM " s" )" +LITERAL-KEY exit
   then +TERM-KEY ;

\ Appends ` WHEN c IS NOT NULL THEN` part p's key, c its column.
: +PART-WHEN ( ^plan ^rel ^spread-part str -- )
   {: plan v:^ p:^ alias:str :}
   v s"  WHEN " +SQL v p alias +PART-UNDER v s"  IS NOT NULL THEN " +SQL
   plan v p alias +PART-KEY ;

\ Appends the key of a value of spread sp: its set part's, else
\ sparql.order's of an unbound value.
: +SPREAD-KEY ( ^plan ^rel ^spread -- )
   {: plan v:^ sp:^ :}
   v s" CASE" +SQL
   sp PART-COUNT 0 ?do
      plan v sp i PART-AT sp SPREAD-ALIAS @ +PART-WHEN
   loop v s"  ELSE ROW(0,NULL,NULL,NULL,NULL)::sparql.order_key END" +SQL ;

\ Appends ORDER BY condition m's key over r: its ORDER-SHAPE value, its
\ term's text where that shape holds IRIs, its parts' keys where it has a
\ spread, else sparql.order of its term. A spread's key is never NULL.
: +ORDER-TERM ( ^plan ^rel ^relation n -- )
   {: plan v:^ r:^ m:n :}
   plan TREE m NODE-A@ {: e:n :}
   plan r m ORDER-SHAPE {: k:n :}
   k -1 > if
      plan k IRIS? if
         v s" ((" +SQL plan v r e +EXPRESSION
         v s\" )->>'value') COLLATE \"C\"" +SQL exit
      then
      plan v r e +VALUE-OVER
      plan k STRINGS? if v s\"  COLLATE \"C\"" +SQL then exit
   then
   plan v r e SPREAD-OVER {: sp:^ :}
   sp NULL-PTR <> if plan v sp +SPREAD-KEY exit then
   v s" sparql.order(" +SQL
   plan v r e +EXPRESSION v s" )" +SQL ;

\ Whether ORDER BY condition m's key over r is an ORDER-SHAPE one NULL
\ exactly where the value is unbound: of a variable r binds only maybe,
\ or of a computed value.
: MAYBE-KEY? ( ^plan ^relation n -- bool )
   {: plan r:^ m:n :}
   plan r m ORDER-SHAPE 0< if false exit then
   plan r plan TREE m NODE-A@ BOUND? 0= ;

\ Appends ` DESC` where ORDER BY condition m is descending; a MAYBE-KEY?
\ key's NULLs sort lowest, as sparql.order sorts an unbound term.
: +DIRECTION ( ^plan ^rel ^relation n -- )
   {: plan v:^ r:^ m:n :}
   plan TREE m NODE-FLAGS@ F-DESC and 0<> {: down:bool :}
   down if v s"  DESC" +SQL then
   plan r m MAYBE-KEY? 0= if exit then
   down if v s"  NULLS LAST" +SQL else v s"  NULLS FIRST" +SQL then ;

\ List n's ORDER BY keys over r, `,`-joined. An expression an earlier key
\ sorts by adds none: rows that tie on that key hold one value for it.
: CONDITION-KEYS ( ^plan ^relation n -- ^rel )
   {: plan r:^ list:n :}
   plan TREE {: state :}
   plan NEW-SQL {: v:^ :}
   plan list NEW-SEEN {: seen:^ :}
   list begin dup 0<> while
      {: each:n :} state each NODE-A@ {: m:n :}
      plan seen m NEW-KEY? if
         v s" ," +SEP plan v r m +ORDER-TERM plan v r m +DIRECTION
      then state each NODE-B@
   repeat drop v ;

\ Appends prefix and node k, the name of a column of CONCAT-ROWS.
: +NODE-COLUMN ( ^rel str n -- )
   {: v:^ prefix:str k:n :} v prefix +SQL v k +INT ;

\ Appends the column of prefix and node k, of form f, as a term.
: +COLUMN-TERM ( ^plan ^rel str n n -- )
   {: plan v:^ prefix:str k:n f:n :}
   f 0< if v prefix k +NODE-COLUMN exit then
   v plan f SHAPE@ SHAPE-OUT @ +SQL v s" (" +SQL
   v prefix k +NODE-COLUMN v s" )" +SQL ;

\ List n's ORDER BY keys over r as CONDITION-KEYS writes them, each read
\ from CONCAT-ROWS's column `oK` of condition node K.
: ORDER-COLUMNS ( ^plan ^relation n -- ^rel )
   {: plan r:^ list:n :}
   plan TREE {: state :}
   plan NEW-SQL {: v:^ :}
   plan list NEW-SEEN {: seen:^ :}
   list begin dup 0<> while
      {: each:n :} state each NODE-A@ {: m:n :}
      plan seen m NEW-KEY? if
         v s" ," +SEP v s" o" m +NODE-COLUMN plan v r m +DIRECTION
      then state each NODE-B@
   repeat drop v ;

\ The aggregate of a call neither COUNT, GROUP_CONCAT nor native, up to
\ `(`: its runtime aggregate, or any_value for SAMPLE.
: FOLD$ ( ^syntax n -- str )
   {: state call:n :}
   state call s" SUM" CALL-IS? if s" sparql.sum(" exit then
   state call s" AVG" CALL-IS? if s" sparql.avg(" exit then
   state call s" MIN" CALL-IS? if s" sparql.min(" exit then
   state call s" MAX" CALL-IS? if s" sparql.max(" exit then
   s" any_value(" ;

\ Whether the call is a GROUP_CONCAT DISTINCT.
: FIRSTS? ( ^syntax n -- bool )
   {: state call:n :}
   state call NODE-FLAGS@ F-DISTINCT and 0<>
   state call s" GROUP_CONCAT" CALL-IS? and ;

\ Appends the call's operand term over r, DISTINCT sparql.normalize of
\ it for DISTINCT.
: +FOLD-OPERAND ( ^plan ^rel ^relation n -- )
   {: plan v:^ r:^ call:n :}
   plan TREE {: state :}
   state call NODE-FLAGS@ F-DISTINCT and 0<> {: unique:bool :}
   unique if v s" DISTINCT sparql.normalize(" +SQL then
   plan v r state state call NODE-A@ NODE-A@ +EXPRESSION
   unique if v s" )" +SQL then ;

\ Ends sparql.concat_bound's call: `)`, and for FIRSTS? the filter on
\ its column `fK` of call node K.
: +BOUND-END ( ^syntax ^rel n -- )
   {: state v:^ call:n :}
   v s" )" +SQL
   state call FIRSTS? 0= if exit then
   v s"  FILTER (WHERE " +SQL v s" f" call +NODE-COLUMN
   v s" =1)" +SQL ;

\ The form of the call's operand over r in its column `cK`.
: OPERAND-FORM ( ^plan ^relation n -- n )
   {: plan r:^ call:n :}
   plan TREE {: state :}
   plan r state state call NODE-A@ NODE-A@ FORM-OVER ;

\ Appends string_agg's text of `cK`, of form f, for FIRSTS? only where
\ `fK` is 1: an ordered aggregate with a FILTER and a computed argument
\ sorts each group itself.
: +CONCAT-TEXT ( ^plan ^rel n n -- )
   {: plan v:^ call:n f:n :}
   plan TREE call FIRSTS? {: firsts:bool :}
   firsts if
      v s" CASE WHEN " +SQL v s" f" call +NODE-COLUMN
      v s" =1 THEN " +SQL
   then
   f -1 > if plan f STRINGS? else false then if
      v s" c" call +NODE-COLUMN
   else plan v s" c" call f +COLUMN-TERM v s" ->>'value'" +SQL then
   firsts if v s"  END" +SQL then ;

\ Ends string_agg's arguments with the call's order over r and `)`.
: +CONCAT-END ( ^plan ^rel ^relation n -- )
   {: plan v:^ r:^ call:n :}
   plan TREE call NODE-C@ {: conditions:n :}
   \ 1 is a constant, not a column: it sorts nothing, yet orders the aggregate.
   conditions 0= if v s"  ORDER BY 1)" +SQL exit then
   v s"  ORDER BY " +SQL v plan r conditions ORDER-COLUMNS +REL
   v s" )" +SQL ;

\ Appends GROUP_CONCAT's separator and the plan's share of the byte limit.
: +CONCAT-ARGS ( ^plan ^rel n -- )
   {: plan v:^ sep:n :}
   v s" ," +SQL plan v sep +SEPARATOR
   v s" ," +SQL v plan PLAN-SHARE @ +INT ;

\ GROUP_CONCAT over r, CONCAT-ROWS's columns, its text of shape k, else
\ its term. sparql.concat_bound, unordered and written first, counts each
\ row before string_agg takes it.
: CONCAT-SQL ( ^plan ^relation n n -- ^rel )
   {: plan r:^ call:n k:n :}
   plan TREE {: state :}
   state call NODE-B@ {: sep:n :}
   plan r call OPERAND-FORM {: f:n :}
   plan NEW-SQL {: v:^ :}
   v s" CASE WHEN sparql.concat_bound(" +SQL
   plan v s" c" call f +COLUMN-TERM
   plan v sep +CONCAT-ARGS state v call +BOUND-END v s"  THEN " +SQL
   k 0< if v s" sparql.term(" +SQL then
   v s" coalesce(string_agg(" +SQL
   plan v call f +CONCAT-TEXT v s" ," +SQL
   plan v sep +SEPARATOR plan v r call +CONCAT-END v s" ,'')" +SQL
   k 0< if v s" )" +SQL then v s"  END" +SQL v ;

\ The call's aggregate over r.
: FOLD-SQL ( ^plan ^relation n -- ^rel )
   {: plan r:^ call:n :}
   plan TREE {: state :}
   state call s" GROUP_CONCAT" CALL-IS? if
      plan r call GENERIC CONCAT-SQL exit
   then
   plan NEW-SQL {: v:^ :}
   v state call FOLD$ +SQL plan v r call +FOLD-OPERAND v s" )" +SQL v ;

\ Appends COUNT's `count(...)` over r.
: +COUNT ( ^plan ^rel ^relation n -- )
   {: plan v:^ r:^ call:n :}
   v s" count(" +SQL
   plan TREE call NODE-FLAGS@ F-DISTINCT and 0<> if
      v s" DISTINCT " +SQL
   then plan v r call +COUNTED v s" )" +SQL ;

\ The call's value over r in k, its CALL-SHAPE there, a store shape.
: VALUE-CALL-SQL ( ^plan ^relation n n -- ^rel )
   {: plan r:^ call:n k:n :}
   plan TREE {: state :}
   state call s" GROUP_CONCAT" CALL-IS? if
      plan r call k CONCAT-SQL exit
   then
   plan NEW-SQL {: v:^ :}
   state call s" COUNT" CALL-IS? if
      plan v r call +COUNT v s" ::numeric" +SQL v exit
   then
   state call s" SAMPLE" CALL-IS? if
      v s" any_value(" +SQL plan v r call +OPERAND v s" )" +SQL v exit
   then
   plan v r call +OPERAND plan call k v NATIVE-SQL ;

\ The aggregate call over the relation, of shape k, its CALL-SHAPE there:
\ VALUE-CALL-SQL's value of a store shape; else its term, COUNT's of
\ count, a NATIVE-SHAPE one's native, any other through FOLD-SQL.
: CALL-SQL ( ^plan ^relation n n -- ^rel )
   {: plan r:^ call:n k:n :}
   k -1 > if plan r call k VALUE-CALL-SQL exit then
   plan TREE {: state :}
   plan r call NATIVE-SHAPE {: x:n :}
   state call s" COUNT" CALL-IS? x -1 > or 0= if
      plan r call FOLD-SQL exit
   then
   plan NEW-SQL {: v:^ :}
   x -1 > if
      plan v r call +OPERAND plan call x v NATIVE-SQL exit
   then
   v s" sparql.number(" +SQL plan v r call +COUNT
   v s" ,'integer')" +SQL v ;

\ Whether every group of r's solutions binds the aggregate call; with GROUP
\ BY, every group has a solution.
: BOUND-CALL? ( ^plan n ^relation n -- bool )
   {: plan query:n r:^ call:n :}
   plan TREE {: state :}
   state call s" COUNT" CALL-IS? if true exit then
   state call s" SUM" CALL-IS? plan r call NATIVE-SHAPE -1 > and if
      true exit
   then
   state query GROUP-BY-NODE 0= if false exit then
   state call s" MIN MAX SAMPLE" CALL-IN? 0= if false exit then
   plan r state state call NODE-A@ NODE-A@ BOUND? ;

\ The call of hash h over the relation, a new aggregate of the plan.
: +AGGREGATE ( ^plan n ^relation n n -- )
   {: plan query:n r:^ call:n h:n :}
   plan r call CALL-SHAPE {: k:n :}
   plan r call k CALL-SQL {: sql:^ :}
   plan PLAN-AGGREGATES @ VEC:PUSH {: a:^ :}
   call a AGGREGATE-NODE ! h a AGGREGATE-DIGEST ! sql a AGGREGATE-SQL !
   plan query r call BOUND-CALL? a AGGREGATE-ALWAYS !
   k a AGGREGATE-NATIVE ! ;

\ The query's aggregates over the relation, into the plan, one for calls
\ that are one.
: AGGREGATES ( ^plan n ^relation -- )
   {: plan query:n r:^ :}
   plan TREE {: state :}
   state query QUERY-AGGREGATES {: calls:n :}
   plan AL 0 [type] aggregate VEC:NEW {: as:^ :}
   as state calls LIST-LENGTH VEC:RESERVE  as plan PLAN-AGGREGATES !
   calls begin dup 0<> while
      {: list:n :} state list NODE-A@ {: call:n :}
      plan call EXPRESSION-HASH {: h:n :}
      plan call h HASHED-AGGREGATE 0< if plan query r call h +AGGREGATE then
      state list NODE-B@
   repeat drop ;

\ Adds the test of each expression of the list over the scope to v.
: CONDITIONS ( ^plan n ^relation ^clause -- )
   {: plan list:n r:^ v:^ :}
   plan TREE {: state :}
   list begin dup 0<> while
      {: each:n :}
      plan r RELATION-BINDINGS @ state each NODE-A@ v +TEST
      state each NODE-B@
   repeat drop ;

\ Adds HAVING's conditions over the scope to v.
: HAVING-SQL ( ^plan n ^relation ^clause -- )
   {: plan query:n r:^ v:^ :}
   plan TREE {: state :}
   state query NODE-D@ begin dup 0<> while
      {: list:n :} state list NODE-A@ {: m:n :}
      state m NODE-K N-HAVING = if plan state m NODE-A@ r v CONDITIONS then
      state list NODE-B@
   repeat drop ;

\ The node of GROUP BY key e's term: an alias's expression, else e when
\ e is no variable and seen does not hold it, else 0.
: KEY-NODE ( ^plan ^VEC:vector<hashed> n -- n )
   {: plan seen:^ e:n :}
   plan TREE {: state :}
   state e NODE-K N-ALIAS = if state e NODE-A@ exit then
   state e NODE-K N-VAR = if 0 exit then
   plan seen e SEEN? if 0 else e then ;

\ Key expression x over r: its term, or where concat its column `kK` of
\ node K in CONCAT-ROWS, its value in its FORM-OVER form.
: KEY-TERM ( ^plan ^relation n bool -- ^rel )
   {: plan r:^ x:n concat:bool :}
   concat 0= if plan r x EXPRESSION-SQL exit then
   plan NEW-SQL {: v:^ :} v s" k" x +NODE-COLUMN v ;

\ GROUP BY key e: a bound variable binds its anchor in g, `(e AS ?v)` ?v
\ to e's VALUE-OVER, its KEY-TERM where concat; another expression's
\ KEY-TERM goes to keys unless seen has it.
: GROUP-KEY ( ^plan ^relation ^relation ^VEC:vector<hashed> n ^rel
      bool -- )
   {: plan r:^ g:^ seen:^ e:n keys:^ concat:bool :}
   plan TREE {: state :}
   g RELATION-BINDINGS @ {: gs:^ :}
   plan seen e KEY-NODE {: x:n :}
   state e NODE-K N-ALIAS = if
      plan state e NODE-B@ VAR {: var:n :}
      concat if
         gs var plan r x FORM-OVER plan r x true KEY-TERM s" " BIND
      else
         plan r x VALUE-OVER {: o:^ :}
         gs var o o BINDING-SQL @ BIND-VALUE
      then plan r x SURE? gs LAST BINDING-ALWAYS ! exit
   then
   state e NODE-K N-VAR <> if
      x 0= if exit then
      keys s" ," +SEP keys plan r x concat KEY-TERM +REL exit
   then
   r RELATION-BINDINGS @ {: bs:^ :}
   bs plan e VAR FIND-VAR {: k:n :}
   k 0< gs plan e VAR FIND-VAR -1 > or if exit then
   bs k VEC:AT gs COPY-BINDING gs LAST true UNKEYED ;

: GROUP-KEYS ( ^plan n ^relation ^relation ^rel bool -- )
   {: plan exprs:n r:^ g:^ keys:^ concat:bool :}
   plan TREE {: state :}
   plan exprs NEW-SEEN {: seen:^ :}
   exprs begin dup 0<> while
      {: list:n :} state list NODE-A@ {: e:n :}
      plan r g seen e keys concat GROUP-KEY
      state list NODE-B@
   repeat drop ;

\ Points g's bindings and the plan's aggregates at their columns under
\ the alias.
: RENAME ( ^plan str ^relation -- )
   {: plan alias:str g:^ :}
   g RELATION-BINDINGS @ {: gs:^ :}
   gs VEC:COUNT 0 ?do
      gs i VEC:AT {: b:^ :}
      plan b alias COLUMN-READ
   loop
   plan alias RENAME-AGGREGATES ;

\ Appends `SELECT` g's columns and the aggregates `FROM` r, grouped by
\ keys and kept by having.
: +GROUPED-SELECT ( ^plan ^rel ^relation ^relation
      ^rel ^clause -- )
   {: plan out:^ r:^ g:^ keys:^ having:^ :}
   g RELATION-BINDINGS @ {: gs:^ :}
   out s" SELECT" +SQL
   gs VEC:COUNT 0 ?do
      i 0<> if out s" ," +SQL then
      gs i VEC:AT {: b:^ :} plan out b b BINDING-SHAPE @ +COLUMN
   loop
   plan out gs VEC:COUNT 0<> +AGGREGATE-COLUMNS
   plan out r +FROM-WHERE
   keys EMPTY? 0= if out s"  GROUP BY " +TEXT out keys +REL then
   having CLAUSE-EMPTY? if exit then
   out s"  HAVING " +TEXT plan out having +CLAUSE ;

\ Closes the derived table in from under a new alias, whose columns then
\ bind g's variables and hold the aggregates.
: CLOSE-GROUPS ( ^plan ^rel ^relation -- )
   {: plan from:^ g:^ :}
   plan NEXT-ALIAS {: alias:str :}
   from s" ) AS " +TEXT from alias +TEXT
   plan alias g RENAME ;

\ g's FROM item: the grouped SELECT of g's keys and the aggregates over r.
: GROUPS-FROM ( ^plan ^relation ^relation ^rel
      ^clause -- )
   {: plan r:^ g:^ keys:^ having:^ :}
   g RELATION-FROM @ {: from:^ :}
   from s" (" +TEXT plan from r g keys having +GROUPED-SELECT
   plan from g CLOSE-GROUPS ;

: +KEY-COLUMNS ( ^rel ^relation -- )
   {: keys:^ g:^ :}
   g RELATION-BINDINGS @ {: gs:^ :}
   gs VEC:COUNT 0 ?do
      keys s" ," +SEP keys gs i VEC:AT +PART-VALUES
   loop ;

\ Whether a call of the list is a GROUP_CONCAT.
: CONCATS-IN? ( ^syntax n -- bool )
   {: state list:n :}
   list begin dup 0<> while
      {: each:n :} state each NODE-A@ {: call:n :}
      state call s" GROUP_CONCAT" CALL-IS? if true exit then
      state each NODE-B@
   repeat drop false ;

\ GROUP BY's keys over r: g's bindings, the other keys' terms to keys;
\ each term KEY-TERM's, concat where the query has a GROUP_CONCAT.
: KEYS-OF ( ^plan n ^relation ^relation ^rel -- )
   {: plan query:n r:^ g:^ keys:^ :}
   plan TREE {: state :}
   state query GROUP-BY-NODE {: grouping:n :}
   grouping 0= if exit then
   state state query QUERY-AGGREGATES CONCATS-IN? {: concat:bool :}
   plan state grouping NODE-A@ r g keys concat GROUP-KEYS ;

\ Appends `,` x `AS` the column of prefix and node k to terms, and `,`
\ that column to names.
: +DERIVED ( ^rel ^rel ^rel str n -- )
   {: terms:^ names:^ x:^ prefix:str k:n :}
   terms s" ," +SEP terms x +REL
   terms s"  AS " +SQL terms prefix k +NODE-COLUMN
   names s" ," +SEP names prefix k +NODE-COLUMN ;

\ Appends the value over r of each GROUP BY key KEY-TERM reads from a
\ column, in its FORM-OVER form.
: +KEY-TERMS ( ^plan n ^relation ^rel ^rel -- )
   {: plan query:n r:^ terms:^ names:^ :}
   plan TREE {: state :}
   state query GROUP-BY-NODE {: grouping:n :}
   grouping 0= if exit then
   state grouping NODE-A@ {: exprs:n :}
   plan exprs NEW-SEEN {: seen:^ :}
   exprs begin dup 0<> while
      {: list:n :} plan seen state list NODE-A@ KEY-NODE {: x:n :}
      x 0<> if
         terms names plan r x FORM-SQL s" k" x +DERIVED
      then state list NODE-B@
   repeat drop ;

\ Appends list n's ORDER BY keys over r as ORDER-COLUMNS reads them.
: +ORDER-TERMS ( ^plan ^relation n ^rel ^rel -- )
   {: plan r:^ list:n terms:^ names:^ :}
   plan TREE {: state :}
   plan list NEW-SEEN {: seen:^ :}
   list begin dup 0<> while
      {: each:n :} state each NODE-A@ {: m:n :}
      plan seen m NEW-KEY? if
         plan NEW-SQL {: x:^ :} plan x r m +ORDER-TERM
         terms names x s" o" m +DERIVED
      then state each NODE-B@
   repeat drop ;

\ Appends GROUP_CONCAT's operand over r in its FORM-OVER form, as its
\ column `cK` of call node K, and its ORDER BY keys.
: +CONCAT-TERM ( ^plan ^relation n ^rel ^rel -- )
   {: plan r:^ call:n terms:^ names:^ :}
   plan TREE {: state :}
   state state call NODE-A@ NODE-A@ {: e:n :}
   terms names plan r e FORM-SQL s" c" call +DERIVED
   plan r state call NODE-C@ terms names +ORDER-TERMS ;

\ Whether the call is a GROUP_CONCAT no call of seen is one with; it
\ joins seen.
: NEW-CONCAT? ( ^plan ^VEC:vector<hashed> n -- bool )
   {: plan seen:^ call:n :}
   plan seen call SEEN? 0=
   plan TREE call s" GROUP_CONCAT" CALL-IS? and ;

\ Appends the terms over r of the list's GROUP_CONCAT calls, one for
\ calls that are one, as AGGREGATES keeps them.
: +CONCAT-TERMS ( ^plan n ^relation ^rel ^rel -- )
   {: plan calls:n r:^ terms:^ names:^ :}
   plan TREE {: state :}
   plan calls NEW-SEEN {: seen:^ :}
   calls begin dup 0<> while
      {: list:n :} state list NODE-A@ {: call:n :}
      plan seen call NEW-CONCAT? if
         plan r call terms names +CONCAT-TERM
      then state list NODE-B@
   repeat drop ;

\ Whether a call of the list is FIRSTS?.
: FIRSTS-IN? ( ^syntax n -- bool )
   {: state list:n :}
   list begin dup 0<> while
      {: each:n :} state state each NODE-A@ FIRSTS? if true exit then
      state each NODE-B@
   repeat drop false ;

\ Appends a FIRSTS? call's column `fK` of call node K: 1 on the first row
\ of each value of a group of parts, a term's sparql.normalize, in its
\ ORDER BY's order over s.
: +FIRST ( ^plan ^rel ^rel ^relation n -- )
   {: plan v:^ parts:^ s:^ call:n :}
   plan TREE call NODE-C@ {: conditions:n :}
   plan s call OPERAND-FORM 0< {: term:bool :}
   v s"  row_number() OVER (PARTITION BY " +SQL
   parts EMPTY? 0= if v parts +REL v s" ," +SQL then
   term if v s" sparql.normalize(" +SQL then
   v s" c" call +NODE-COLUMN term if v s" )" +SQL then
   conditions 0<> if
      v s"  ORDER BY " +SQL v plan s conditions ORDER-COLUMNS +REL
   then v s" ) AS " +SQL v s" f" call +NODE-COLUMN ;

\ Appends `,` and the column of each FIRSTS? call of the query over s,
\ CONCAT-ROWS's, one for calls that are one, to v.
: +FIRST-COLUMNS ( ^plan n ^relation ^rel -- )
   {: plan query:n s:^ v:^ :}
   plan TREE {: state :}
   state query QUERY-AGGREGATES {: calls:n :}
   plan NEW-RELATION {: g:^ :} plan NEW-SQL {: parts:^ :}
   plan query s g parts KEYS-OF parts g +KEY-COLUMNS
   plan calls NEW-SEEN {: seen:^ :}
   calls begin dup 0<> while
      {: list:n :} state list NODE-A@ {: call:n :}
      plan seen call NEW-CONCAT? state call FIRSTS? and if
         v s" ," +SQL plan v parts s call +FIRST
      then state list NODE-B@
   repeat drop ;

\ r's solutions beside cols, `,`-joined `x AS name` items, a derived
\ table. OFFSET 0 keeps PostgreSQL from copying the items into readers.
: DERIVED ( ^plan ^relation ^rel -- ^relation )
   {: plan r:^ cols:^ :}
   plan NEW-SQL {: t:^ :}
   t s" (" +TEXT plan t r +SELECT-LIST
   r RELATION-BINDINGS @ VEC:COUNT 0<> if t s" ," +SQL then
   t s"  " +SQL t cols +REL plan t r +FROM-WHERE
   t s"  OFFSET 0)" +TEXT
   plan NEW-SQL {: from:^ :}
   plan t r RELATION-BINDINGS @ from +TABLE {: bs:^ :}
   plan from plan NEW-CLAUSE bs RELATION-OF {: s:^ :}
   r RELATION-EMPTY? s RELATION-EMPTY! s ;

\ r's solutions as a derived table of the columns KEY-TERM and CONCAT-SQL
\ read, then FIRSTS? calls' columns above it if any; r with no GROUP_CONCAT.
: CONCAT-ROWS ( ^plan n ^relation -- ^relation )
   {: plan query:n r:^ :}
   plan TREE query QUERY-AGGREGATES {: calls:n :}
   plan TREE calls CONCATS-IN? 0= if r exit then
   plan NEW-SQL {: terms:^ :} plan NEW-SQL {: names:^ :}
   plan query r terms names +KEY-TERMS
   plan calls r terms names +CONCAT-TERMS
   plan r terms DERIVED {: s:^ :}
   plan TREE calls FIRSTS-IN? 0= if s exit then
   plan query s names +FIRST-COLUMNS
   plan s names DERIVED ;

\ g's FROM item over r, with HAVING. A GROUP BY that leaves no key still
\ answers no group for no solution.
: GROUPS-OF ( ^plan n ^relation ^relation ^rel -- )
   {: plan query:n r:^ g:^ keys:^ :}
   plan NEW-CLAUSE {: having:^ :}
   plan query g having HAVING-SQL
   keys g +KEY-COLUMNS
   plan TREE query GROUP-BY-NODE 0<> keys EMPTY? and if
      plan having plan TEXTS s" count(*)>0" TEXT-REL +CONDITION
   then
   plan r g keys having GROUPS-FROM ;

;package
