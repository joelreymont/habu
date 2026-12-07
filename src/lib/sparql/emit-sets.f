\ emit-sets.f - the sets statement, which reads first the sets of rows the
\ compile hoists, so the main statement takes their rows as arrays and
\ PostgreSQL plans its joins on their actual row counts, which it cannot
\ estimate for a materialized CTE.
\ Where the sets are split, a hoist that writes a CTE that can still be a
\ set records its columns, each named as its body's select list names it
\ and typed as its form: a term's jsonb, else its shape's `type`, empty
\ where the description gives none.
\ The hoists are HOIST-DISTINCT's reach, HOIST's union arms written AS
\ MATERIALIZED, both in emit-arms.f, and PAIRS-CTE's walk steps in
\ emit-walk.f; a WITH inside a derived table (JOIN-MET's, THROUGH-CTE's, a
\ walk's own) is no hoist, since its body may read the rows around it.
\ A set is such a CTE of the statement's WITH written AS MATERIALIZED, of
\ one column at least, each typed, whose body names no other CTE of the
\ WITH: no identifier token of its text equals another's name. NEXT-ALIAS
\ makes each name unique in the statement, so a token of host SQL that
\ equals one only keeps a set a CTE.
\ STORAGE CLASS. CALLER-OWNED: the records live in the statement's
\ allocator, the names in the query's arena.

require src/lib/arena.f
require src/lib/vector.f
require src/lib/fmt.f
require src/lib/sparql/iri.f
require src/lib/sparql/store.f
require src/lib/sparql/statement.f
require src/lib/sparql/write.f
require src/lib/sparql/segs.f
require src/lib/sparql/emit-plan.f
require src/lib/sparql/emit-binding.f

package SPARQL
private

\ The SQL type of a column of the form: jsonb for a term, else the
\ shape's type, empty where the store gives none.
: FORM-TYPE ( ^plan n -- str )
   {: plan form:n :}
   form 0< if s" jsonb" exit then
   plan form SHAPE@ SHAPE-TYPE @ ;

\ Gives the CTE no set columns yet, in the statement's allocator.
: START-SET ( ^plan ^cte -- )
   {: plan c:^ :}
   plan PLAN-STATEMENT @ TEXTS-AL @ 0 [type] set-col VEC:NEW
   c CTE-SET ! ;

\ Appends a column of the name and type to the CTE's set.
: +SET-COL ( ^cte str str -- )
   {: c:^ name:str type:str :}
   c CTE-SET @ VEC:PUSH {: col:^ :}
   name col SET-COL-NAME ! type col SET-COL-TYPE ! ;

\ Appends to the CTE's set the columns +COLUMN writes of the binding:
\ `vK` of its form, or each part `vK_i` of its spread.
: +BINDING-SET ( ^plan ^cte ^binding -- )
   {: plan c:^ b:^ :}
   plan TREE s" v" b BINDING-VAR @ FMT:INT$ JOIN$ {: name:str :}
   b BINDING-SPREAD @ {: sp:^ :}
   sp NULL-PTR = if
      c name plan b BINDING-SHAPE @ FORM-TYPE +SET-COL exit
   then
   plan TREE name s" _" JOIN$ {: under:str :}
   sp PART-COUNT 0 ?do
      c plan TREE under i FMT:INT$ JOIN$
      plan sp i PART-AT SPREAD-PART-SHAPE @ FORM-TYPE +SET-COL
   loop ;

\ Whether the byte may stand in an unquoted SQL identifier.
: IDENT? ( n -- bool )
   {: byte:n :}
   byte 128 >= byte [char] _ = or byte [char] $ = or if true exit then
   byte [char] 0 >= byte [char] 9 <= and if true exit then
   byte 32 or {: low:n :} low [char] a >= low [char] z <= and ;

\ The bytes of the identifier token at the offset, 0 where none is there.
: TOKEN-LEN ( str n -- n )
   {: text:str at:n :}
   at begin
      dup text STR:LEN < if text STR:DATA over + c@ IDENT? else false then
   while 1+ repeat at - ;

\ Whether the name is that of a CTE of the list from first other than c.
: OTHER-CTE? ( str ^cte ^cte -- bool )
   {: name:str first:^ c:^ :}
   first begin dup NULL-PTR <> while
      {: e:^ :}
      e c <> if e CTE-NAME @ name STR:=CI if true exit then then
      e CTE-NEXT @
   repeat drop false ;

\ Whether an identifier token of the text names a CTE of the list from
\ first other than c.
: READS-OTHER? ( str ^cte ^cte -- bool )
   {: text:str first:^ c:^ :}
   0 begin dup text STR:LEN < while
      {: at:n :} text at TOKEN-LEN {: k:n :}
      k 0= if at 1+ else
         text STR:DATA at + k >str first c OTHER-CTE? if true exit then
         at k +
      then
   repeat drop false ;

\ Whether every column of the set has a type; false for no column.
: TYPED? ( ^VEC:vector<set-col> -- bool )
   {: cols:^ :}
   cols VEC:COUNT 0= if false exit then
   cols VEC:COUNT 0 ?do
      cols i VEC:AT SET-COL-TYPE @ STR:LEN 0= if false unloop exit then
   loop true ;

: MATERIALIZED? ( ^cte -- bool )
   CTE-AS @ MATCH cte-as
      plain OF false ENDOF
      materialized OF true ENDOF
      inlined OF false ENDOF
   ;MATCH ;

\ Whether c's body reads a CTE of the list from first other than c.
: READS-CTE? ( ^plan ^cte ^cte -- bool )
   {: plan first:^ c:^ :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   work ARENA:ALLOCATOR {: al:^ :}
   al 0 [type] u8 VEC:NEW {: text:^ :}
   al text NEW-SINK c CTE-BODY @ WRITE-REL
   text VEC:BYTES first c READS-OTHER?
   work mark ARENA:CUT ;

\ Whether c of the list from first is a set.
: SET? ( ^plan ^cte ^cte -- bool )
   {: plan first:^ c:^ :}
   c MATERIALIZED? 0= if false exit then
   c CTE-SET @ {: cols:^ :}
   cols NULL-PTR = if false exit then
   cols TYPED? 0= if false exit then
   plan first c READS-CTE? 0= ;

\ Where the plan splits, the last CTE is a set of r's columns as +SELECT-LIST
\ writes them, unless its AS or body fails SET? now: nothing later undoes it.
: RELATION-SET ( ^plan ^relation -- )
   {: plan r:^ :}
   plan PLAN-SPLIT @ 0= if exit then
   plan PLAN-CTES @ {: cs:^ :}
   cs CTES-LAST @ {: c:^ :}
   c MATERIALIZED? 0= if exit then
   plan cs CTES-FIRST @ c READS-CTE? if exit then
   plan c START-SET
   r RELATION-BINDINGS @ {: bs:^ :}
   bs LEN 0 ?do plan c bs i VEC:AT +BINDING-SET loop ;

\ Appends `$k::type[]`.
: +ARRAY-PARAM ( ^rel n str -- )
   {: v:^ k:n type:str :}
   v s" $" +SQL v k +INT v s" ::" +SQL v type +SQL v s" []" +SQL ;

\ The body that reads set c from its arrays, parameters from $k on:
\ `(SELECT * FROM unnest($k::type[],...) AS name(columns))`.
: UNNEST-BODY ( ^plan ^cte n -- ^rel )
   {: plan c:^ k:n :}
   c CTE-SET @ {: cols:^ :}
   plan PLAN-STATEMENT @ NEW-REL {: v:^ :}
   v s" (SELECT * FROM unnest(" +SQL
   cols VEC:COUNT 0 ?do
      i 0<> if v s" ," +SQL then
      v k i + cols i VEC:AT SET-COL-TYPE @ +ARRAY-PARAM
   loop
   v s" ) AS " +SQL v c CTE-NAME @ +SQL v s" (" +SQL
   cols VEC:COUNT 0 ?do
      i 0<> if v s" ," +SQL then v cols i VEC:AT SET-COL-NAME @ +SQL
   loop
   v s" ))" +SQL v ;

\ Appends set c's arrays as the derived table sK: one scan of c, an
\ array_agg of each column, so the arrays align, `{}` for no row.
: +ARRAYS ( ^rel ^cte n -- )
   {: v:^ c:^ k:n :}
   c CTE-SET @ {: cols:^ :}
   v s" (SELECT " +SQL
   cols VEC:COUNT 0 ?do
      i 0<> if v s" ," +SQL then
      v s" COALESCE(array_agg(" +SQL v c CTE-NAME @ +SQL v s" ." +SQL
      v cols i VEC:AT SET-COL-NAME @ +SQL v s" ),'{}')" +SQL
   loop
   v s"  FROM " +SQL v c CTE-NAME @ +SQL v s" ) AS s" +SQL v k +INT ;

\ Adds set c to the sets statement's CTEs ws and derived tables from, its
\ arrays the parameters from $k on, and makes the main statement read it
\ from them; answers the parameter after its last.
: TAKE-SET ( ^plan ^ctes ^rel ^cte n -- n )
   {: plan ws:^ from:^ c:^ k:n :}
   plan PLAN-STATEMENT @ TEXTS-AL @ ws c CTE-NAME @
   CTE-AS-MATERIALIZED false c CTE-BODY @ +CTE
   from s" ," +SEP from c k +ARRAYS
   plan c k UNNEST-BODY c CTE-BODY ! CTE-AS-INLINED c CTE-AS !
   k c CTE-SET @ VEC:COUNT + ;

\ Appends to sets the sets statement of the main statement, and makes the
\ main statement read each set from its arrays, numbered after the plan's
\ parameters; appends nothing where the plan's CTEs hold no set.
: SPLIT-SETS ( ^plan ^VEC:vector<u8> -- )
   {: plan sets:^ :}
   plan PLAN-STATEMENT @ {: ts:^ :}
   ts TEXTS-AL @ NEW-CTES {: ws:^ :}
   ts NEW-REL {: from:^ :}
   plan PLAN-CTES @ CTES-FIRST @ {: first:^ :}
   plan PLAN-ARGUMENTS @ SEG-COUNT 1+
   first begin dup NULL-PTR <> while
      {: k:n c:^ :}
      plan first c SET? if plan ws from c k TAKE-SET else k then
      c CTE-NEXT @
   repeat 2drop
   ws CTES-FIRST @ NULL-PTR = if exit then
   ts NEW-REL {: s:^ :}
   s ws CTES-FIRST @ +WITH s s" SELECT * FROM " +SQL s from +REL
   plan AL NULL-PTR NEW-SINK {: count:^ :}
   count s WRITE-REL
   sets  sets VEC:COUNT count SINK-COUNT @ +  VEC:RESERVE
   plan AL sets NEW-SINK s WRITE-REL ;

;package
