\ Grouping: aggregates, ORDER BY keys, GROUP_CONCAT, HAVING and group
\ keys.
\
\ A query that GROUP BY or an aggregate groups reads its groups, a derived
\ table grouped on its keys' anchors, native where native, whose columns
\ hold the keys and the aggregates. HAVING's conditions read those columns
\ in the WHERE above: inside the grouped SELECT, PostgreSQL lets an EXISTS's
\ sub-select read a grouped column, never a grouped expression. An
\ aggregate is a value its readers take in its shape where the store has
\ one: COUNT a numeric count in the number root; MIN and MAX without
\ DISTINCT of a variable bound always to a column of a numeric shape
\ holding xsd:integer and xsd:decimal, a text shape holding xsd:string or
\ an instant shape, the column's min or max, text compared COLLATE "C" and
\ the result COLLATE "default", which yields to a text column's collation;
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
require src/lib/sparql/lex.f
require src/lib/vector.f
require src/lib/sparql/expression.f
require src/lib/sparql/validate.f
require src/lib/sparql/statement.f
require src/lib/sparql/write.f
require src/lib/sparql/emit-plan.f
require src/lib/sparql/emit-parameter.f
require src/lib/sparql/emit-binding.f
require src/lib/sparql/emit-triple.f
require src/lib/sparql/emit-candidate.f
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

: NATIVE-SHAPE ( ^plan ^relation n -- n )
   {: plan r:^ call:n :}
   plan TREE {: state :}
   state call NODE-FLAGS@ F-DISTINCT and 0<> if -1 exit then
   state call OP-SUM OP? state call OP-AVG OP? or 0= if -1 exit then
   plan r state state call NODE-A@ NODE-A@ BOUND-SHAPE {: k:n :}
   k 0< if -1 exit then
   plan k NUMBERS? if k else -1 then ;

\ PostgreSQL has no min(boolean); an IRI's native column need not
\ sort in RDF lexical order.
: EXTREME-SHAPE ( ^plan ^relation n -- n )
   {: plan r:^ call:n :}
   plan TREE {: state :}
   state call NODE-FLAGS@ F-DISTINCT and 0<> if GENERIC exit then
   plan r state state call NODE-A@ NODE-A@ BOUND-SHAPE {: k:n :}
   k 0< if GENERIC exit then
   plan k NUMBERS? plan k STRINGS? or plan k INSTANTS? or
   if k else GENERIC then ;

: SAMPLE-SHAPE ( ^plan ^relation n -- n )
   {: plan r:^ call:n :}
   plan TREE {: state :}
   state call NODE-FLAGS@ F-DISTINCT and 0<> if GENERIC exit then
   state state call NODE-A@ NODE-A@ {: e:n :}
   plan r e VAR-SHAPE {: k:n :}
   k 0< if GENERIC exit then
   plan r e VAR-BINDING BINDING-SPREAD @ NULLABLE:SOME?
   if GENERIC else k then ;

: CALL-SHAPE ( ^plan ^relation n -- n )
   {: plan r:^ call:n :}
   plan TREE {: state :}
   state call OP-COUNT OP? if plan NUMBER-ROOT exit then
   state call OP-GROUP-CONCAT OP? if plan STRING-ROOT exit then
   state call NODE-OP@ OP-MIN OP-MAX BETWEEN? if
      plan r call EXTREME-SHAPE exit
   then
   state call OP-SAMPLE OP? if plan r call SAMPLE-SHAPE exit then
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
   v s" sparql.number(CASE WHEN " +SQL v cnt +REL
   v s" =0 THEN 0 WHEN octet_length(" +SQL
   v s" sparql.format_decimal" total +APPLY
   v s" )<=16383 THEN " +SQL v s" trim_scale" total +APPLY
   v s" /" +SQL v cnt +REL v s"  END,CASE WHEN " +SQL v cnt +REL
   v s" =0 THEN 'integer' ELSE 'decimal' END)" +SQL v ;

\ The call's min or max of column c of shape k, text by code point.
: EXTREME-SQL ( ^plan n n ^rel -- ^rel )
   {: plan call:n k:n c:^ :}
   plan NEW-SQL {: v:^ :}
   plan TREE call OP-MIN OP? {: least:bool :}
   least if v s" min(" +SQL else v s" max(" +SQL then
   v c +REL
   plan k STRINGS? if v s\"  COLLATE \"C\") COLLATE \"default\"" +SQL v exit then
   v s" )" +SQL v ;

: NATIVE-EXTREME? ( ^syntax n n -- bool )
   {: state call:n k:n :}
   k -1 > state call NODE-OP@ OP-MIN OP-MAX BETWEEN? and ;

\ Whether each aggregate is a native MIN or MAX PostgreSQL may answer from an
\ index's end; text's COLLATE "C" leaves it no index of the default collation.
: EXTREMES? ( ^plan -- bool )
   {: plan :}
   plan TREE {: state :} plan PLAN-AGGREGATES @ {: as:^ :}
   as VEC:COUNT 0 ?do
      as i VEC:AT {: a:^ :} a AGGREGATE-CALL-NATIVE @ {: k:n :}
      state a AGGREGATE-CALL-NODE @ k NATIVE-EXTREME? 0= if false unloop exit then
      plan k STRINGS? if false unloop exit then
   loop true ;

: NATIVE-SQL ( ^plan n n ^rel -- ^rel )
   {: plan call:n k:n c:^ :}
   plan TREE {: state :}
   state call OP-SUM OP? if plan c SUM-SQL exit then
   state call OP-AVG OP? if plan c AVG-SQL exit then
   plan call k c EXTREME-SQL ;

\ Whether m is an ORDER BY condition whose expression seen does not
\ hold; that expression joins seen.
: NEW-KEY? ( ^plan ^VEC:vector<hashed> n -- bool )
   {: plan seen:^ m:n :}
   plan TREE {: state :}
   state m NODE-K N-ORDER <> if false exit then
   state seen state m NODE-A@ SEEN? 0= ;

: SHAPE-OVER ( ^plan ^relation n -- n )
   {: plan r:^ e:n :}
   plan TREE e VARIABLE? if plan r e VAR-SHAPE exit then
   plan PLAN-SCOPE @ {: outer :}
   plan AL plan r RELATION-BINDINGS @ SEEN NULLABLE:SOME plan PLAN-SCOPE !
   plan e FORM-SHAPE-OF outer plan PLAN-SCOPE ! ;

: +VALUE-OVER ( ^plan ^rel ^relation n -- )
   {: plan v:^ r:^ e:n :}
   plan TREE e VARIABLE? if v plan r e VAR-BINDING +BINDING exit then
   plan PLAN-SCOPE @ {: outer :}
   v REL-TEXTS @ TEXTS-AL @ plan r RELATION-BINDINGS @ SEEN
   NULLABLE:SOME plan PLAN-SCOPE ! plan v e +VALUE-OF outer plan PLAN-SCOPE ! ;

: FORM-OVER ( ^plan ^relation n -- n )
   {: plan r:^ e:n :}
   plan r e SHAPE-OVER {: k:n :} k 0< if GENERIC else k then ;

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

: VAR-SPREAD ( ^plan ^relation n -- nullable<spread> )
   {: plan r:^ e:n :}
   plan e FOUND-VAR {: var:n :}
   var 0< if NULLABLE:NONE exit then
   r RELATION-BINDINGS @ {: bs:^ :}
   bs var FIND-VAR {: k:n :}
   k 0< if NULLABLE:NONE exit then
   bs k VEC:AT BINDING-SPREAD @ ;

: +PART-FIELD ( ^plan ^rel ^spread-part str str -- )
   {: plan v:^ p:^ alias:str name:str :}
   v s" (" +SQL plan v p alias +PART-TERM
   v s" )->>'" +SQL v name +SQL v s" '" +SQL ;

: +TERM-KEY ( ^plan ^rel ^spread-part str -- )
   {: plan v:^ p:^ alias:str :}
   v s" sparql.order(" +SQL plan v p alias +PART-TERM v s" )" +SQL ;

: +IRI-KEY ( ^plan ^rel ^spread-part str -- )
   {: plan v:^ p:^ alias:str :}
   v s" ROW(2,NULL," +SQL plan v p alias s" value" +PART-FIELD
   v s" ,NULL,NULL)::sparql.order_key" +SQL ;

: +STRING-KEY ( ^plan ^rel ^spread-part str -- )
   {: plan v:^ p:^ alias:str :}
   v s" ROW(7,NULL," +SQL plan v p alias +PART-UNDER
   v s" ,lower((" +SQL plan v p alias s" xml:lang" +PART-FIELD
   v s\" ) COLLATE \"C\")," +SQL plan v p alias s" datatype" +PART-FIELD
   v s" )::sparql.order_key" +SQL ;

: +LITERAL-KEY ( ^plan ^rel ^spread-part str str str -- )
   {: plan v:^ p:^ alias:str head:str tail:str :}
   v s" ROW(" +SQL v head +SQL plan v p alias +PART-UNDER v tail +SQL
   v s" ," +SQL plan v p alias s" value" +PART-FIELD
   v s" ,NULL," +SQL plan v p alias s" datatype" +PART-FIELD
   v s" )::sparql.order_key" +SQL ;

\ Native keys must equal sparql.order(out(c)), including lexical
\ and datatype tie-breakers.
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

: +PART-WHEN ( ^plan ^rel ^spread-part str -- )
   {: plan v:^ p:^ alias:str :}
   v s"  WHEN " +SQL plan v p alias +PART-UNDER
   v s"  IS NOT NULL THEN " +SQL
   plan v p alias +PART-KEY ;

\ b's spread, else a spread of one part, its native value.
: ARM-SPREAD ( ^plan ^binding -- ^spread )
   {: plan b:^ :} b BINDING-SPREAD @ MATCH nullable
      none OF ENDOF
      some OF exit ENDOF
   ;MATCH
   plan AL 1 [type] spread-part VEC:NEW {: ps:^ :} ps 0 VEC:AT {: p:^ :}
   b BINDING-SHAPE @ p SPREAD-PART-SHAPE !
   b BINDING-SQL @ PART-SOURCE-WRITTEN p SPREAD-PART-SOURCE !
   plan AL [type] spread ALLOC:NEW {: c:^ :}
   s" " c SPREAD-ALIAS ! ps c SPREAD-PARTS ! NULLABLE:NONE c SPREAD-CHOSEN ! c ;

\ A choice's key is the key of the arm it takes: a term's sparql.order, a
\ native value's as a one-part spread's.
: +SPREAD-KEY ( ^plan ^rel ^spread -- )
   {: plan v:^ sp:^ :}
   sp SPREAD-CHOSEN @ MATCH nullable
      none OF ENDOF
      some OF {: c:^ :}
         plan PLAN-OUT @ {: out:^ :} v plan PLAN-OUT !
         plan c [: c CHOSEN-ARMS @ swap VEC:AT
            dup BINDING-SHAPE @ 0< over BINDING-SPREAD @ NULLABLE:SOME? 0=
            and if
               v s" sparql.order(" +SQL v swap +TERM v s" )" +SQL
            else over swap ARM-SPREAD v swap RECURSE then ;]
         s" " +CHOOSE
         out plan PLAN-OUT ! exit
      ENDOF
   ;MATCH
   v s" CASE" +SQL
   sp PART-COUNT 0 ?do
      plan v sp i PART-AT sp SPREAD-ALIAS @ +PART-WHEN
   loop v s"  END" +SQL ;

\ Appends the key of the spread, if any, to v; whether it did.
: +KEY-OF ( ^plan ^rel nullable<spread> -- bool )
   {: plan v:^ s :}
   s MATCH nullable
      none OF false ENDOF
      some OF plan v rot +SPREAD-KEY true ENDOF
   ;MATCH ;

\ Appends the key of e's spread over r to v, a choice's from a work binding
\ cut once it is written; whether e has a spread.
: +SPREAD-OVER ( ^plan ^rel ^relation n -- bool )
   {: plan v:^ r:^ e:n :}
   plan TREE e VARIABLE? if plan v plan r e VAR-SPREAD +KEY-OF exit then
   plan PLAN-SCOPE @ {: outer :}
   v REL-TEXTS @ TEXTS-AL @ plan r RELATION-BINDINGS @ SEEN
   NULLABLE:SOME plan PLAN-SCOPE !
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan e FORM-OF {: f:^ :}
   f FORM-ROOTS @ NULLABLE:SOME? 0= if
      work mark ARENA:CUT outer plan PLAN-SCOPE ! false exit
   then
   plan e f WORK-VALUE nip {: b:^ rg:^ m1:n :} outer plan PLAN-SCOPE !
   plan v b BINDING-SPREAD @ +KEY-OF plan rg mark m1 END-WORK ;

\ Appends condition m's key over r, NULL exactly where its value is unbound.
: +ORDER-TERM ( ^plan ^rel ^relation n -- )
   {: plan v:^ r:^ m:n :}
   plan TREE m NODE-A@ {: e:n :}
   plan r m ORDER-SHAPE {: k:n :}
   k -1 > if
      plan k IRIS? if
         v s" ((" +SQL plan v r e +EXPRESSION
         v s\" )->>'value') COLLATE \"C\"" +SQL exit
      then
      plan k STRINGS? if
         v s" (" +SQL plan v r e +VALUE-OVER v s\" ) COLLATE \"C\"" +SQL exit
      then
      plan v r e +VALUE-OVER exit
   then
   plan v r e +SPREAD-OVER if exit then
   v s" sparql.order(" +SQL
   plan v r e +EXPRESSION v s" )" +SQL ;

\ Whether condition m's value over r can be unbound.
: MAYBE-KEY? ( ^plan ^relation n -- bool )
   {: plan r:^ m:n :}
   plan r plan TREE m NODE-A@ BOUND? 0= ;

\ What follows ORDER BY condition m's key over r; an unbound value's NULL
\ key sorts lowest (SPARQL 1.1 section 15.1).
: DIRECTION$ ( ^plan ^relation n -- str )
   {: plan r:^ m:n :}
   plan TREE m NODE-FLAGS@ F-DESC and 0<> {: down:bool :}
   plan r m MAYBE-KEY? if
      down if s"  DESC NULLS LAST" else s"  NULLS FIRST" then exit
   then
   down if s"  DESC" else s" " then ;

\ One of a query's sort keys: its value where the query being written sorts.
STRUCTURE order-key DERIVE addr
   FIELD sql ^rel
   FIELD direction str
;STRUCTURE

: +ORDER-KEY ( ^VEC:vector<order-key> ^rel str -- )
   {: keys:^ sql:^ direction:str :}
   keys VEC:PUSH {: k:^ :}
   sql k ORDER-KEY-SQL ! direction k ORDER-KEY-DIRECTION ! ;

\ Whether variable node e is unbound in r or one constant in every row.
: CONSTANT-VAR? ( ^plan ^relation n -- bool )
   {: plan r:^ e:n :}
   r RELATION-BINDINGS @ {: bs:^ :}
   bs plan e FOUND-VAR FIND-VAR {: k:n :}
   k 0< if true exit then
   bs k VEC:AT {: b:^ :}
   b BINDING-ALWAYS? b BINDING-TERM @ STR:LEN 0<> and ;

\ Whether condition m's value is the same in each of r's solutions.
: CONSTANT-ORDER? ( ^plan ^relation n -- bool )
   {: plan r:^ m:n :}
   true plan TREE dup m NODE-A@
   [: [: plan r rot CONSTANT-VAR? ;] SAME-LEAF ;] WALK ;

\ List n's ORDER BY conditions but those an earlier one sorts by: rows that
\ tie on that key hold one value for it.
: ORDER-CONDITIONS ( ^plan n -- ^VEC:vector<n> )
   {: plan list:n :}
   plan AL 0 [type] n VEC:NEW {: ms:^ :}
   list 0= if ms exit then
   plan TREE {: state :}
   plan list NEW-SEEN {: seen:^ :}
   list begin dup 0<> while
      {: each:n :} state each NODE-A@ {: m:n :}
      plan seen m NEW-KEY? if m ms VEC:PUSH ! then state each NODE-B@
   repeat drop ms ;

\ ORDER-CONDITIONS ms, less in place those that do not sort r: a constant
\ adds no key.
: KEY-CONDITIONS ( ^plan ^relation ^VEC:vector<n> -- ^VEC:vector<n> )
   {: plan r:^ ms:^ :}
   0 ms VEC:COUNT 0 ?do
      ms i VEC:AT @ {: m:n :}
      plan r m CONSTANT-ORDER? 0= if m over ms swap VEC:AT ! 1+ then
   loop ms swap VEC:RESIZE-N ms ;

\ The keys of ORDER BY conditions ms over r.
: CONDITION-KEYS ( ^plan ^relation ^VEC:vector<n> -- ^VEC:vector<order-key> )
   {: plan r:^ ms:^ :}
   plan AL 0 [type] order-key VEC:NEW {: keys:^ :}
   plan PLAN-NODE @ {: was:n :}
   ms VEC:COUNT 0 ?do
      ms i VEC:AT @ {: m:n :} m plan PLAN-NODE !
      plan NEW-SQL {: v:^ :} plan v r m +ORDER-TERM
      keys v plan r m DIRECTION$ +ORDER-KEY
   loop  was plan PLAN-NODE !  keys ;

\ Whether ORDER BY's keys over r, bare and ascending, lead r's grouping
\ columns in order.
: KEYS-GROUPED? ( ^plan ^relation n -- bool )
   {: plan r:^ query:n :}
   plan TREE {: state :}
   r RELATION-BINDINGS @ {: bs:^ :}
   r RELATION-GROUPED @ {: grouped:n :}
   0 state query NODE-D@ begin dup 0<> while
      {: j:n list:n :} state list NODE-A@ {: m:n :}
      state m NODE-K N-ORDER = if
         state m NODE-A@ {: e:n :}
         state e NODE-K N-VAR <> if false exit then
         bs plan e VAR FIND-VAR {: k:n :}
         k -1 > k j < and if j else
            k j <> j grouped < 0= or if false exit then
            state m NODE-FLAGS@ F-DESC and 0<> if false exit then
            plan r m MAYBE-KEY? if false exit then
            plan r m ORDER-SHAPE {: shape:n :}
            shape 0< if false exit then
            plan shape IRIS? plan shape STRINGS? or if false exit then
            j 1+
         then
      else j then state list NODE-B@
   repeat 2drop true ;

\ Appends prefix and node k, the name of a column of CONCAT-ROWS.
: +NODE-COLUMN ( ^rel str n -- )
   {: v:^ prefix:str k:n :} v prefix +SQL v k +INT ;

: +COLUMN-TERM ( ^plan ^rel str n n -- )
   {: plan v:^ prefix:str k:n f:n :}
   f 0< if v prefix k +NODE-COLUMN exit then
   v plan f SHAPE@ SHAPE-OUT @ +OPEN-CALL
   v prefix k +NODE-COLUMN v s" )" +SQL ;

\ List n's ORDER BY keys over r, `,`-joined, each read from CONCAT-ROWS's
\ column `oK` of condition node K; a repeated expression adds none.
: ORDER-COLUMNS ( ^plan ^relation n -- ^rel )
   {: plan r:^ list:n :}
   plan TREE {: state :}
   plan NEW-SQL {: v:^ :}
   plan list NEW-SEEN {: seen:^ :}
   list begin dup 0<> while
      {: each:n :} state each NODE-A@ {: m:n :}
      plan seen m NEW-KEY? if
         v s" ," +SEP v s" o" m +NODE-COLUMN v plan r m DIRECTION$ +SQL
      then state each NODE-B@
   repeat drop v ;

\ The aggregate of a call neither COUNT, GROUP_CONCAT nor native, up to
\ `(`: its runtime aggregate, or any_value for SAMPLE.
: FOLD$ ( ^syntax n -- str )
   {: state call:n :}
   state call OP-SUM OP? if s" sparql.sum(" exit then
   state call OP-AVG OP? if s" sparql.avg(" exit then
   state call OP-MIN OP? if s" sparql.min(" exit then
   state call OP-MAX OP? if s" sparql.max(" exit then
   s" any_value(" ;

\ Whether the call is a GROUP_CONCAT DISTINCT.
: FIRSTS? ( ^syntax n -- bool )
   {: state call:n :}
   state call NODE-FLAGS@ F-DISTINCT and 0<>
   state call OP-GROUP-CONCAT OP? and ;

\ Appends the call's operand term over r, DISTINCT sparql.normalize of
\ it for DISTINCT.
: +FOLD-OPERAND ( ^plan ^rel ^relation n -- )
   {: plan v:^ r:^ call:n :}
   plan TREE {: state :}
   state call NODE-FLAGS@ F-DISTINCT and 0<> {: unique:bool :}
   unique if v s" DISTINCT " +SQL v s" sparql.normalize" +OPEN-CALL then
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

: OPERAND-FORM ( ^plan ^relation n -- n )
   {: plan r:^ call:n :}
   plan TREE {: state :}
   plan r state state call NODE-A@ NODE-A@ FORM-OVER ;

\ An ordered aggregate with FILTER and a computed argument sorts
\ each group itself.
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

\ sparql.concat_bound, unordered and written first, counts each row
\ before string_agg takes it.
: CONCAT-SQL ( ^plan ^relation n n -- ^rel )
   {: plan r:^ call:n k:n :}
   plan TREE {: state :}
   state call NODE-B@ {: sep:n :}
   plan r call OPERAND-FORM {: f:n :}
   plan NEW-SQL {: v:^ :}
   v s" CASE WHEN sparql.concat_bound(" +SQL
   plan v s" c" call f +COLUMN-TERM
   plan v sep +CONCAT-ARGS state v call +BOUND-END v s"  THEN " +SQL
   k 0< if v s" sparql.term" +OPEN-CALL then
   v s" coalesce(string_agg(" +SQL
   plan v call f +CONCAT-TEXT v s" ," +SQL
   plan v sep +SEPARATOR plan v r call +CONCAT-END v s" ,'')" +SQL
   k 0< if v s" )" +SQL then v s"  END" +SQL v ;

\ The call's aggregate over r.
: FOLD-SQL ( ^plan ^relation n -- ^rel )
   {: plan r:^ call:n :}
   plan TREE {: state :}
   state call OP-GROUP-CONCAT OP? if
      plan r call GENERIC CONCAT-SQL exit
   then
   plan NEW-SQL {: v:^ :}
   v state call FOLD$ +SQL plan v r call +FOLD-OPERAND v s" )" +SQL v ;

: +COUNT ( ^plan ^rel ^relation n -- )
   {: plan v:^ r:^ call:n :}
   v s" count(" +SQL
   plan TREE call NODE-FLAGS@ F-DISTINCT and 0<> if
      v s" DISTINCT " +SQL
   then plan v r call +COUNTED v s" )" +SQL ;

: VALUE-CALL-SQL ( ^plan ^relation n n -- ^rel )
   {: plan r:^ call:n k:n :}
   plan TREE {: state :}
   state call OP-GROUP-CONCAT OP? if
      plan r call k CONCAT-SQL exit
   then
   plan NEW-SQL {: v:^ :}
   state call OP-COUNT OP? if
      plan v r call +COUNT v s" ::numeric" +SQL v exit
   then
   state call OP-SAMPLE OP? if
      v s" any_value(" +SQL plan v r call +OPERAND v s" )" +SQL v exit
   then
   plan v r call +OPERAND plan call k v NATIVE-SQL ;

: CALL-SQL ( ^plan ^relation n n -- ^rel )
   {: plan r:^ call:n k:n :}
   k -1 > if plan r call k VALUE-CALL-SQL exit then
   plan TREE {: state :}
   plan r call NATIVE-SHAPE {: x:n :}
   state call OP-COUNT OP? x -1 > or 0= if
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
   state call OP-COUNT OP? if true exit then
   state call OP-SUM OP? plan r call NATIVE-SHAPE -1 > and if
      true exit
   then
   state query GROUP-BY-NODE 0= if false exit then
   state call NODE-OP@ OP-MIN OP-MAX BETWEEN?
   state call OP-SAMPLE OP? or 0= if false exit then
   plan r state state call NODE-A@ NODE-A@ BOUND? ;

\ The call of hash h over the relation, a new aggregate of the plan.
: +AGGREGATE ( ^plan n ^relation n n -- )
   {: plan query:n r:^ call:n h:n :}
   plan r call CALL-SHAPE {: k:n :}
   plan r call k CALL-SQL {: sql:^ :}
   plan PLAN-AGGREGATES @ VEC:PUSH {: a:^ :}
   call a AGGREGATE-CALL-NODE ! h a AGGREGATE-CALL-DIGEST ! sql a AGGREGATE-CALL-SQL !
   plan query r call BOUND-CALL? a AGGREGATE-CALL-ALWAYS !
   k a AGGREGATE-CALL-NATIVE ! ;

\ The query's aggregates over the relation, into the plan, one for calls
\ that are one; each call keeps its aggregate's index.
: AGGREGATES ( ^plan n ^relation -- )
   {: plan query:n r:^ :}
   plan TREE {: state :}
   state query QUERY-AGGREGATES {: calls:n :}
   plan AL 0 [type] aggregate-call VEC:NEW {: as:^ :}
   as state calls LIST-LENGTH VEC:RESERVE-N  as plan PLAN-AGGREGATES !
   calls begin dup 0<> while
      {: list:n :} state list NODE-A@ {: call:n :}
      state call EXPRESSION-HASH {: h:n :}
      plan call h HASHED-AGGREGATE {: k:n :}
      k 0< if plan query r call h +AGGREGATE then
      plan call k 0< if as VEC:COUNT 1- else k then KEEP-AGGREGATE
      state list NODE-B@
   repeat drop ;

\ The list cells of HAVING's conditions, each, as a FILTER node does, holding
\ its expression at A.
: HAVINGS ( ^plan n -- nullable<VEC:vector<n>> )
   {: plan query:n :}
   plan TREE {: state :}
   INDEXES state query NODE-D@ begin dup 0<> while
      {: list:n :} state list NODE-A@ {: m:n :}
      state m NODE-K N-HAVING = if
         state m NODE-A@ begin dup 0<> while
            {: each:n :} plan swap each +INDEX  state each NODE-B@
         repeat drop
      then state list NODE-B@
   repeat drop ;

\ The node of GROUP BY key e's term: an alias's expression, else e when
\ e is no variable and seen does not hold it, else 0.
: KEY-NODE ( ^plan ^VEC:vector<hashed> n -- n )
   {: plan seen:^ e:n :}
   plan TREE {: state :}
   state e NODE-K N-ALIAS = if state e NODE-A@ exit then
   state e NODE-K N-VAR = if 0 exit then
   state seen e SEEN? if 0 else e then ;

: KEY-TERM ( ^plan ^texts ^relation n bool -- ^rel )
   {: plan ts:^ r:^ x:n concat:bool :}
   ts NEW-REL {: v:^ :}
   concat if v s" k" x +NODE-COLUMN else plan v r x +EXPRESSION then v ;

\ Binds GROUP BY key e in gs, or pushes its term, a work rel, to terms.
: GROUP-KEY ( ^plan ^relation ^VEC:vector<binding> ^VEC:vector<hashed> n
      ^VEC:vector<^rel> bool -- )
   {: plan r:^ gs:^ seen:^ e:n terms:^ concat:bool :}
   plan TREE {: state :}
   plan seen e KEY-NODE {: x:n :}
   state e NODE-K N-ALIAS = if
      plan state e NODE-B@ VAR {: var:n :}
      concat if
         gs var plan r x FORM-OVER plan plan TEXTS r x true KEY-TERM
         s" " BIND
      else
         plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
         plan r x VALUE-OVER {: o:^ :}
         o BINDING-SHAPE @ o BINDING-SPREAD @ o BINDING-SQL @
         {: shape:n sp sql:^ :}
         work mark ARENA:CUT gs var shape sp sql BIND-SPREAD
      then plan r x SURE? gs LAST BINDING-ALWAYS! exit
   then
   state e NODE-K N-VAR <> if
      x 0= if exit then
      plan plan WORK-AL NEW-TRANSIENT r x concat KEY-TERM
      terms VEC:PUSH ! exit
   then
   r RELATION-BINDINGS @ {: bs:^ :}
   bs plan e VAR FIND-VAR {: k:n :}
   k 0< gs plan e VAR FIND-VAR -1 > or if exit then
   bs k VEC:AT gs COPY-BINDING gs LAST true UNKEYED ;

: GROUP-KEYS ( ^plan n ^relation ^VEC:vector<binding> ^VEC:vector<^rel>
      bool -- )
   {: plan exprs:n r:^ gs:^ terms:^ concat:bool :}
   plan TREE {: state :}
   plan exprs NEW-SEEN {: seen:^ :}
   plan PLAN-NODE @ {: was:n :}
   exprs begin dup 0<> while
      {: list:n :} state list NODE-A@ {: e:n :}
      e plan PLAN-NODE !  plan r gs seen e terms concat GROUP-KEY
      state list NODE-B@
   repeat drop  was plan PLAN-NODE ! ;

\ The keys of ks PostgreSQL adds as hidden: each no earlier key and no
\ entry of gs writes, compared as PostgreSQL's parser reads them.
: UNLISTED ( ^plan ^VEC:vector<binding> ^VEC:vector<^rel> -- n )
   {: plan gs:^ ks:^ :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   work ARENA:ALLOCATOR 0 [type] str VEC:NEW {: ts:^ :}
   0 ks VEC:COUNT 0 ?do
      plan ks i VEC:AT @ PLAIN-TEXT {: t:str :}
      ts t LISTS-NAME? 0= if
         t ts VEC:PUSH !  plan gs t LISTS-KEY? 0= if 1+ then
      then
   loop work mark ARENA:CUT ;

\ Points g's bindings and the plan's aggregates at their columns under
\ the alias.
: RENAME ( ^plan str ^relation -- )
   {: plan alias:str g:^ :}
   g RELATION-BINDINGS @ {: gs:^ :}
   gs VEC:COUNT 0 ?do
      gs i VEC:AT {: b:^ :}
      plan b alias false COLUMN-READ
   loop
   plan alias RENAME-AGGREGATES ;

\ u, or where its FROM begins with a rows read of an origin with a `scan` and
\ it is WHOLE?, a copy whose FROM reads F through a scan slot.
: SCAN-READ ( ^plan ^relation -- ^relation )
   {: plan u:^ :}
   u RELATION-READ @ {: rd:^ :}
   rd NULL-PTR = if u exit then
   u WHOLE? 0= if u exit then
   plan WORK-AL [type] relation ALLOC:NEW {: c:^ :} u @ c !
   plan rd ROWS-READ-ORIGIN @ rd ROWS-READ-TEST @ rd ROWS-READ-NUMBER @
   SCAN-FROM c RELATION-FROM ! c ;

\ Appends `SELECT` g's columns and aggregates `FROM` r grouped by keys, hidden
\ of them no entry; with none, no solution is one group unless some.
: +GROUPED-SELECT ( ^plan ^rel ^relation ^relation
      ^rel n bool bool bool -- )
   {: plan out:^ r:^ g:^ keys:^ hidden:n some:bool named:bool semi:bool :}
   g RELATION-BINDINGS @ {: gs:^ :}
   plan gs SQL-WIDTH plan PLAN-AGGREGATES @ VEC:COUNT + hidden +
   CHECK-WIDTH
   plan out g named +SELECT-AS
   plan out gs VEC:COUNT 0<> named +AGGREGATE-COLUMNS
   \ Semi: no keys; g's FROM holds the rows a row of r meets under g's WHERE.
   semi if
      out g RELATION-FROM @ +FROM-OF
      out s"  WHERE EXISTS (SELECT" +TEXT out r RELATION-FROM @ +FROM-OF
      out s"  WHERE " +TEXT plan out g RELATION-WHERE @ +CLAUSE
      r RELATION-WHERE @ {: c:^ :}
      c CLAUSE-EMPTY? 0= if out s"  AND " +SQL plan out c +CLAUSE then
      out s" )" +TEXT out +SUBPLAN exit
   then
   plan out plan r SCAN-READ +FROM-WHERE
   keys EMPTY? 0= if out s"  GROUP BY " +TEXT out keys +REL exit then
   some if out s"  HAVING count(*)>0" +TEXT then ;

\ Closes the derived table in from under a new alias, whose columns then bind
\ g's variables and hold the aggregates, marked where from holds a scan slot.
: CLOSE-GROUPS ( ^plan ^rel ^relation -- )
   {: plan from:^ g:^ :}
   plan NEXT-ALIAS {: alias:str :}
   from s" ) AS " +TEXT from alias +TEXT
   plan alias g RENAME
   from OPENS? 0= if exit then
   plan PLAN-AGGREGATES @ {: as:^ :}
   as VEC:COUNT 0 ?do as i VEC:AT AGGREGATE-CALL-SQL @ +READS-AGGREGATE loop ;

\ Whether the expression's text is `true` or `false`, in any parentheses.
: BOOLEAN-LITERAL? ( ^plan ^rel -- bool )
   {: plan x:^ :}
   plan PLAN-CURSORS @ CURSORS-A @ {: v:^ :}
   v 0 VEC:RESIZE v x ENTER-REL
   0 begin v LEFT$ s" (" STR:STARTS-WITH? while v 1 PASS 1+ repeat
   {: deep:n :}
   v LEFT$ {: t:str :}
   t s" true" STR:STARTS-WITH? if x SQL-LEN deep 2 * 4 + = exit then
   t s" false" STR:STARTS-WITH? if x SQL-LEN deep 2 * 5 + = exit then
   false ;

\ Appends `::boolean` to b's GROUP BY key where b is a test decided while
\ compiling: PostgreSQL rejects a bare literal, and equates the cast to it.
: +KEY-CAST ( ^plan ^rel ^binding -- )
   {: plan keys:^ b:^ :}
   plan b BINDING-SQL @ BOOLEAN-LITERAL? if keys s" ::boolean" +SQL then ;

\ Appends b's values as GROUP BY's expressions, cast by +KEY-CAST.
: +KEY-VALUES ( ^plan ^rel ^binding -- )
   {: plan keys:^ b:^ :}
   plan keys b +PART-VALUES plan keys b +KEY-CAST ;

: +KEY-COLUMNS ( ^plan ^rel ^VEC:vector<binding> -- )
   {: plan keys:^ gs:^ :}
   gs VEC:COUNT 0 ?do
      keys s" ," +SEP plan keys gs i VEC:AT +KEY-VALUES
   loop ;

\ Whether a call of the list is a GROUP_CONCAT.
: CONCATS-IN? ( ^syntax n -- bool )
   {: state list:n :}
   list begin dup 0<> while
      {: each:n :}
      state state each NODE-A@ OP-GROUP-CONCAT OP? if true exit then
      state each NODE-B@
   repeat drop false ;

\ GROUP BY's keys over r: the group's bindings to gs, other keys' KEY-TERMs
\ to keys, concat with a GROUP_CONCAT; answers those terms.
: KEY-TERMS ( ^plan n ^relation ^VEC:vector<binding> ^rel
      -- ^VEC:vector<^rel> )
   {: plan query:n r:^ gs:^ keys:^ :}
   plan TREE {: state :}
   plan WORK-AL 0 [type] ^rel VEC:NEW {: terms:^ :}
   state query GROUP-BY-NODE {: grouping:n :}
   grouping 0= if terms exit then
   state state query QUERY-AGGREGATES CONCATS-IN? {: concat:bool :}
   plan state grouping NODE-A@ r gs terms concat GROUP-KEYS
   terms VEC:COUNT 0 ?do keys s" ," +SEP keys terms i VEC:AT @ +REL loop
   terms ;

\ As KEY-TERMS; answers the terms PostgreSQL adds as hidden to gs's list.
: KEYS-OF ( ^plan n ^relation ^VEC:vector<binding> ^rel -- n )
   {: plan query:n r:^ gs:^ keys:^ :}
   plan query r gs keys KEY-TERMS {: terms:^ :} plan gs terms UNLISTED ;

\ Appends `,` x `AS` the column of prefix and node k to terms, and `,`
\ that column to names: one entry each.
: +DERIVED ( ^rel ^rel ^rel str n -- )
   {: terms:^ names:^ x:^ prefix:str k:n :}
   terms s" ," +SEP terms x +REL
   terms s"  AS " +SQL terms prefix k +NODE-COLUMN
   names s" ," +SEP names prefix k +NODE-COLUMN ;

\ Appends the query's GROUP BY key terms over r; answers their entries.
: +KEY-TERMS ( ^plan n ^relation ^rel ^rel -- n )
   {: plan query:n r:^ terms:^ names:^ :}
   plan TREE {: state :}
   state query GROUP-BY-NODE {: grouping:n :}
   grouping 0= if 0 exit then
   state grouping NODE-A@ {: exprs:n :}
   plan exprs NEW-SEEN {: seen:^ :}
   0 exprs begin dup 0<> while
      {: list:n :} plan seen state list NODE-A@ KEY-NODE {: x:n :}
      x 0<> if
         terms names plan r x FORM-SQL s" k" x +DERIVED 1+
      then state list NODE-B@
   repeat drop ;

\ Appends list n's ORDER BY keys over r as ORDER-COLUMNS reads them;
\ answers their entries.
: +ORDER-TERMS ( ^plan ^relation n ^rel ^rel -- n )
   {: plan r:^ list:n terms:^ names:^ :}
   plan TREE {: state :}
   plan list NEW-SEEN {: seen:^ :}
   0 list begin dup 0<> while
      {: each:n :} state each NODE-A@ {: m:n :}
      plan seen m NEW-KEY? if
         plan NEW-SQL {: x:^ :} plan x r m +ORDER-TERM
         terms names x s" o" m +DERIVED 1+
      then state each NODE-B@
   repeat drop ;

\ Appends the call's term and its ORDER BY keys; answers their entries.
: +CONCAT-TERM ( ^plan ^relation n ^rel ^rel -- n )
   {: plan r:^ call:n terms:^ names:^ :}
   plan TREE {: state :}
   state state call NODE-A@ NODE-A@ {: e:n :}
   terms names plan r e FORM-SQL s" c" call +DERIVED
   plan r state call NODE-C@ terms names +ORDER-TERMS 1+ ;

\ Whether the call is a GROUP_CONCAT no call of seen is one with; it
\ joins seen.
: NEW-CONCAT? ( ^plan ^VEC:vector<hashed> n -- bool )
   {: plan seen:^ call:n :}
   plan TREE seen call SEEN? 0=
   plan TREE call OP-GROUP-CONCAT OP? and ;

\ Appends the terms over r of the list's GROUP_CONCAT calls, one for
\ calls that are one, as AGGREGATES keeps them; answers their entries.
: +CONCAT-TERMS ( ^plan n ^relation ^rel ^rel -- n )
   {: plan calls:n r:^ terms:^ names:^ :}
   plan TREE {: state :}
   plan calls NEW-SEEN {: seen:^ :}
   0 calls begin dup 0<> while
      {: list:n :} state list NODE-A@ {: call:n :}
      plan seen call NEW-CONCAT? if
         plan r call terms names +CONCAT-TERM +
      then state list NODE-B@
   repeat drop ;

\ Whether a call of the list is FIRSTS?.
: FIRSTS-IN? ( ^syntax n -- bool )
   {: state list:n :}
   list begin dup 0<> while
      {: each:n :} state state each NODE-A@ FIRSTS? if true exit then
      state each NODE-B@
   repeat drop false ;

\ Appends the call's first-row column over s; answers its window's hidden keys:
\ the operand under sparql.normalize, as parts and ORDER BY are s's columns.
: +FIRST ( ^plan ^rel ^rel ^relation n -- n )
   {: plan v:^ parts:^ s:^ call:n :}
   plan TREE call NODE-C@ {: conditions:n :}
   plan s call OPERAND-FORM 0< {: term:bool :}
   v s"  row_number() OVER (PARTITION BY " +SQL
   parts EMPTY? 0= if v parts +REL v s" ," +SQL then
   term if v s" sparql.normalize" +OPEN-CALL then
   v s" c" call +NODE-COLUMN term if v s" )" +SQL then
   conditions 0<> if
      v s"  ORDER BY " +SQL v plan s conditions ORDER-COLUMNS +REL
   then v s" ) AS " +SQL v s" f" call +NODE-COLUMN
   term if 1 else 0 then ;

\ Appends `,` and the column of each FIRSTS? call over s, one per alike call,
\ to v; answers its entries and the hidden keys their windows add.
: +FIRST-COLUMNS ( ^plan n ^relation ^rel -- n )
   {: plan query:n s:^ v:^ :}
   plan TREE {: state :}
   state query QUERY-AGGREGATES {: calls:n :}
   plan 0 NEW-BINDINGS {: gs:^ :}
   plan NEW-SQL {: parts:^ :}
   plan query s gs parts KEY-TERMS drop plan parts gs +KEY-COLUMNS
   plan calls NEW-SEEN {: seen:^ :}
   0 calls begin dup 0<> while
      {: list:n :} state list NODE-A@ {: call:n :}
      plan seen call NEW-CONCAT? state call FIRSTS? and if
         v s" ," +SQL plan v parts s call +FIRST + 1+
      then state list NODE-B@
   repeat drop ;

\ r's solutions beside cols, `x AS name` items adding n entries, a derived
\ table; OFFSET 0 keeps PostgreSQL from copying the items into readers.
: DERIVED ( ^plan ^relation ^rel n -- ^relation )
   {: plan r:^ cols:^ n:n :}
   plan r RELATION-BINDINGS @ SQL-WIDTH n + CHECK-WIDTH
   plan NEW-SQL {: t:^ :}
   t s" (" +TEXT plan t r +SELECT-LIST
   r RELATION-BINDINGS @ VEC:COUNT 0<> if t s" ," +SQL then
   t s"  " +SQL t cols +REL plan t plan r SCAN-READ +FROM-WHERE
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
   plan calls r terms names +CONCAT-TERMS + {: n:n :}
   plan r terms n DERIVED {: s:^ :}
   plan TREE calls FIRSTS-IN? 0= if s exit then
   plan query s names +FIRST-COLUMNS {: m:n :}
   plan s names n m + DERIVED ;

\ g's FROM item over r, grouped by keys, hidden of them no column writes. A
\ GROUP BY that leaves no key still answers no group for no solution.
: GROUPS-OF ( ^plan n ^relation ^relation ^rel n -- )
   {: plan query:n r:^ g:^ keys:^ hidden:n :}
   keys EMPTY? if g RELATION-BINDINGS @ VEC:COUNT else 0 then
   >U32 g RELATION-GROUPED !
   plan keys g RELATION-BINDINGS @ +KEY-COLUMNS
   g RELATION-FROM @ {: from:^ :}
   from s" (" +TEXT
   plan from r g keys hidden plan TREE query GROUP-BY-NODE 0<> true false
   +GROUPED-SELECT
   plan from g CLOSE-GROUPS 1 g +TABLES ;

;package
