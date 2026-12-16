\ emit.f - a parsed query compiled to one PostgreSQL statement on the native
\ columns the store describes. Its parameters are the query's constants and
\ names and the strings of the store's `rows` calls; no query text but an
\ operator's or built-in function's name enters the statement.
\
\ SELECT's expressions bind as BIND's do, over the solutions, each a maybe
\ binding but an always bound aggregate's. DISTINCT groups the projected
\ columns. ORDER BY's keys sort the solutions; under DISTINCT they sort the
\ groups where the projected names decide them, else number the solutions,
\ and each group sorts by its first one's number. The projection, sorted and
\ sliced, is one derived table, which the document or a subquery reads. The
\ document is ordered by the keys, columns of that table, and each query
\ between the table and the document states that order: PostgreSQL loses
\ track of a derived table's order where the query reading it states none,
\ and sorts wherever it cannot see the stated one, as past a hash join after
\ the slice. Sliced groups read directly from a GROUP BY whose columns the
\ keys, ascending, lead are sliced above a table that sorts them all, so
\ PostgreSQL may group the sorted solutions and stop at the slice where it
\ would hash every group.
\ The running byte total is in no order: some first rows pass the limit
\ exactly when all of them do.
\ STORAGE CLASS. CALLER-OWNED: everything lives in the syntax's arena, a
\ step's scratch in its work arena, an unkept branch, a UNION's or GRAPH's
\ branch that keeps none built unless it is one UNION, an EXISTS's, a walk's,
\ a nested group's and an OPTIONAL group's records unless the group is one
\ triple or one UNION, in blocks of the syntax's arena later regions reuse.

require src/lib/arena.f
require src/lib/sparql/parse.f
require src/lib/sparql/expression.f
require src/lib/sparql/validate.f
require src/lib/sparql/store.f
require src/lib/json/write.f
require src/lib/map.f
require src/lib/sparql/syntax.f
require src/lib/sparql/lex.f
require src/lib/sparql/segs.f
require src/lib/vector.f
require src/lib/sparql/statement.f
require src/lib/sparql/region.f
require src/lib/sparql/write.f
require src/lib/sparql/emit-plan.f
require src/lib/sparql/emit-parameter.f
require src/lib/sparql/emit-binding.f
require src/lib/sparql/emit-filter.f
require src/lib/pg-parameter.f
require src/lib/sparql/emit-candidate.f
require src/lib/sparql/emit-triple.f
require src/lib/sparql/emit-table.f
require src/lib/sparql/emit-union.f
require src/lib/sparql/emit-item.f
require src/lib/sparql/emit-reads.f
require src/lib/sparql/emit-alias.f
require src/lib/sparql/emit-fold.f
require src/lib/sparql/emit-aggregate.f
require src/lib/sparql/emit-branch-aggregate.f

package SPARQL
private

\ The query's LIMIT and OFFSET.
: SLICE-SQL ( ^plan n ^rel -- )
   {: plan query:n v:^ :}
   plan TREE {: state :}
   state query NODE-D@ begin dup 0<> while
      {: list:n :} state list NODE-A@ {: m:n :}
      state m NODE-K {: kind:n :}
      kind N-LIMIT = kind N-OFFSET = or if
         kind N-LIMIT = if v s"  LIMIT " +SQL else v s"  OFFSET " +SQL then
         plan v state m NODE-VALUE@ +NUMBER-ARG
         v s" ::bigint" +SQL
      then state list NODE-B@
   repeat drop ;

\ How many of SELECT's items are expressions, `(e AS ?x)`.
: EXPRESSION-COUNT ( ^plan n -- n )
   {: plan query:n :}
   plan TREE {: state :}
   0 state query NODE-A@ begin dup 0<> while
      {: list:n :} state list NODE-A@ {: e:n :}
      state e NODE-K N-ALIAS = if 1+ then
      state list NODE-B@
   repeat drop ;

\ SELECT's expressions in order, one extension, so a later one reads an
\ earlier one's variable; r's bindings get room first, so no BIND moves them.
: EXTEND ( ^plan n ^relation -- )
   {: plan query:n r:^ :}
   plan TREE {: state :}
   plan AL 0 [type] n VEC:NEW {: filters:^ :}
   r RELATION-BINDINGS @ {: bs:^ :}
   bs  bs VEC:COUNT plan query EXPRESSION-COUNT +  VEC:RESERVE-N
   plan PLAN-NODE @ {: was:n :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan r NEW-EXTENSION {: ext:^ :}
   state query NODE-A@ begin dup 0<> while
      {: list:n :} state list NODE-A@ {: e:n :}
      list plan TOP-CELL!
      state e NODE-K N-ALIAS = if
         e plan PLAN-NODE !  plan NULL-PTR r e filters ext +ALIAS
      then
      state list NODE-B@
   repeat drop  plan NULL-PTR r 0 ext true CLOSE-VOLATILE
   plan NULL-PTR r filters ext CLOSE-ASKED  plan r ext CLOSE-LATERAL
   work mark ARENA:CUT
   plan query r NAME-PROJECTED
   was plan PLAN-NODE ! ;

\ The keys of ORDER BY's conditions ms over the scope; none without ORDER BY.
: ORDER-KEYS ( ^plan ^relation ^VEC:vector<n> -- ^VEC:vector<order-key> )
   {: plan r:^ ms:^ :}
   plan r plan r ms KEY-CONDITIONS CONDITION-KEYS ;

\ Appends the keys' values and directions, `,`-joined.
: +KEY-LIST ( ^rel ^VEC:vector<order-key> -- )
   {: v:^ keys:^ :}
   keys VEC:COUNT 0 ?do
      keys i VEC:AT {: k:^ :}
      i 0<> if v s" ," +SQL then
      v k ORDER-KEY-SQL @ +REL v k ORDER-KEY-DIRECTION @ +SQL
   loop ;

\ Appends ` ORDER BY` the keys, nothing for none.
: +ORDER ( ^rel ^VEC:vector<order-key> -- )
   {: v:^ keys:^ :}
   keys VEC:COUNT 0= if exit then
   v s"  ORDER BY " +SQL v keys +KEY-LIST ;

\ The keys PostgreSQL adds as hidden entries to cols' list sorted or windowed
\ by them: each no earlier key and no column writes, as its parser reads them.
: HIDDEN-KEYS ( ^plan ^VEC:vector<binding> ^VEC:vector<order-key> -- n )
   {: plan cols:^ keys:^ :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   work ARENA:ALLOCATOR 0 [type] str VEC:NEW {: ts:^ :}
   0 keys VEC:COUNT 0 ?do
      plan keys i VEC:AT ORDER-KEY-SQL @ PLAIN-TEXT {: t:str :}
      ts t LISTS-NAME? 0= if
         t ts VEC:PUSH !  plan cols t LISTS-KEY? 0= if 1+ then
      then
   loop work mark ARENA:CUT ;

\ Appends ` x AS oJ` after cols for each key, x its value, which the keys
\ name oJ from there on.
: +SORT-COLUMNS ( ^plan ^VEC:vector<binding> ^VEC:vector<order-key> ^rel -- )
   {: plan cols:^ keys:^ v:^ :}
   keys VEC:COUNT 0 ?do
      keys i VEC:AT ORDER-KEY-SQL {: sql:^ :}
      plan NEW-SQL {: c:^ :} c s" o" +SQL c i +INT
      cols VEC:COUNT i + 0<> if v s" ," +SQL then
      v s"  " +SQL v sql @ +REL v s"  AS " +SQL v c +REL
      c sql !
   loop ;

\ SELECT's projected variable nodes.
: NAMES ( ^plan n -- ^VEC:vector<n> )
   {: plan query:n :}
   plan TREE {: state :}
   state query QUERY-NAMES {: list:n :}
   plan AL state list LIST-LENGTH [type] n VEC:NEW-N {: names:^ :}
   list names VEC:COUNT 0 ?do
      {: l:n :} state l NODE-A@ names i VEC:AT !
      state l NODE-B@
   loop drop names ;

\ The document before its first binding. Its writer ends here, so the plan's
\ writer keeps only a term's room.
: HEAD-JSON ( ^plan ^VEC:vector<n> -- str )
   {: plan names:^ :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan work NEW-WRITER
   JSON:WRITE-OBJECT-START s" head" JSON:WRITE-KEY
   JSON:WRITE-OBJECT-START s" vars" JSON:WRITE-KEY JSON:WRITE-ARRAY-START
   names VEC:COUNT 0 ?do
      i 0<> if JSON:WRITE-COMMA then
      plan TREE names i VEC:AT @ TEXT$ JSON:WRITE-STRING
   loop
   JSON:WRITE-ARRAY-END JSON:WRITE-OBJECT-END JSON:WRITE-COMMA
   s" results" JSON:WRITE-KEY JSON:WRITE-OBJECT-START
   s" bindings" JSON:WRITE-KEY JSON:WRITE-ARRAY-START WRITER$
   work mark ARENA:CUT ;

\ Whether a projected variable is maybe bound; at is bs's VAR-PLACES.
: MAYBE? ( ^plan ^VEC:vector<binding> ^VEC:vector<n> ^VEC:vector<n> -- bool )
   {: plan bs:^ at:^ names:^ :}
   names VEC:COUNT 0 ?do
      at plan names i VEC:AT @ VAR VAR-PLACE {: k:n :}
      k -1 > if
         bs k VEC:AT BINDING-ALWAYS? 0= if true unloop exit then
      then
   loop false ;

\ PostgreSQL passes a function 100 arguments at most.
50 constant OBJECT-PAIRS

\ Appends what separates an object's next pair from the n before it.
: +NEXT-PAIR ( ^rel n -- )
   {: v:^ n:n :}
   n 0= if exit then
   n OBJECT-PAIRS mod 0= if v s" )||jsonb_build_object(" +SQL exit then
   v s" ," +SQL ;

\ A binding object of the projected variables bound in the relation; an
\ unbound one's NULL member is stripped.
: +OBJECT ( ^plan ^relation ^VEC:vector<n> ^rel -- )
   {: plan r:^ names:^ v:^ :}
   r RELATION-BINDINGS @ {: bs:^ :}
   plan bs VAR-PLACES {: at:^ :}
   plan bs at names MAYBE? {: maybe:bool :}
   maybe if v s" jsonb_strip_nulls(" +SQL else v s" (" +SQL then
   v s" jsonb_build_object(" +SQL
   0 names VEC:COUNT 0 ?do
      names i VEC:AT @ {: node:n :}
      at plan node VAR VAR-PLACE {: k:n :}
      k -1 > if
         dup v swap +NEXT-PAIR 1+
         plan v plan TREE node TEXT$ +TEXT-ARG v s" ," +SQL
         plan v bs k VEC:AT +TERM
      then
   loop drop v s" ))::text" +SQL ;

\ The projected columns, native where native, made distinct by GROUP BY; with
\ keys each keeps its first place under them, column i, the key answered.
\ The query's own keyless p ends OFFSET 0: pulled up, its columns span many
\ relations, and PostgreSQL's group estimate compares each pair of them, cubic
\ in the columns; a sub-SELECT's p stays open, so an outer restriction or meet
\ reaches the star's tables. With keys, row_number() keeps p apart already.
: DISTINCT-SQL ( ^plan ^relation ^VEC:vector<n> ^VEC:vector<order-key>
      -- ^relation ^VEC:vector<order-key> )
   {: plan r:^ names:^ keys:^ :}
   r RELATION-BINDINGS @ {: bs:^ :}
   plan NEW-RELATION {: d:^ :}
   d RELATION-BINDINGS @ {: ds:^ :}
   plan PLAN-NODE @ {: was:n :}
   names VEC:COUNT 0<> if names 0 VEC:AT @ plan PLAN-NODE ! then
   plan NEXT-ALIAS {: alias:str :}  was plan PLAN-NODE !
   plan NEW-SQL {: inner:^ :} plan NEW-SQL {: cols:^ :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan bs VAR-PLACES {: at:^ :}
   names VEC:COUNT 0 ?do
      at plan names i VEC:AT @ VAR VAR-PLACE {: k:n :}
      k -1 > if
         bs k VEC:AT {: b:^ :}
         inner s" ," +SEP plan inner b b BINDING-SHAPE @ +COLUMN
         cols s" ," +SEP cols s" p." b +COLUMN-NAMES
         b ds COPY-BINDING
      then
   loop
   plan ds SQL-WIDTH
   keys VEC:COUNT 0<> if 1+ plan ds keys HIDDEN-KEYS + then CHECK-WIDTH
   ds VEC:COUNT 0 ?do plan ds i VEC:AT alias false COLUMN-READ loop
   work mark ARENA:CUT
   ds VEC:COUNT >U32 d RELATION-GROUPED !
   d RELATION-FROM @ {: from:^ :}
   from s" (SELECT " +TEXT from cols +REL
   keys VEC:COUNT 0<> if
      cols EMPTY? 0= if from s" ," +TEXT then
      from s" min(p.i) AS i" +TEXT
      inner s" ," +SEP inner s"  row_number() OVER (ORDER BY " +SQL
      inner keys +KEY-LIST inner s" ) AS i" +SQL
   then
   from s"  FROM (SELECT" +TEXT from inner +REL
   plan from plan r SCAN-READ +FROM-WHERE
   plan PLAN-SELECTING @ 0= keys VEC:COUNT 0= and if
      from s"  OFFSET 0" +TEXT
   then from s" ) AS p" +TEXT
   cols EMPTY? 0= if
      from s"  GROUP BY " +TEXT from cols +REL
   else from s"  HAVING count(*)>0" +TEXT then
   from s" ) AS " +TEXT from alias +TEXT
   keys VEC:COUNT 0= if d keys exit then
   plan NEW-SQL {: c:^ :} c alias +SQL c s" .i" +SQL
   plan AL 0 [type] order-key VEC:NEW {: place:^ :}
   place c s" " +ORDER-KEY d place ;

\ Whether bs, at its VAR-PLACES, is the projection as it stands: name i's
\ place i, its variable in frame into already binding i's, and no late
\ item to add a column. FIND-IN adds no variable where VAR-IN would.
: AS-BOUND? ( ^plan ^VEC:vector<binding> ^VEC:vector<n> ^VEC:vector<n> n
      nullable<VEC:vector<^item>> -- bool )
   {: plan bs:^ at:^ names:^ into:n late :}
   late MATCH nullable
      none OF ENDOF
      some OF VEC:COUNT 0<> if false exit then ENDOF
   ;MATCH
   names VEC:COUNT bs VEC:COUNT <> if false exit then
   names VEC:COUNT 0 ?do
      names i VEC:AT @ {: node:n :}
      plan node plan PLAN-FRAME @ FIND-IN {: k:n :}
      k 0< if false unloop exit then
      at k VAR-PLACE i <> if false unloop exit then
      plan node into FIND-IN bs i VEC:AT BINDING-VAR @ <>
      if false unloop exit then
   loop true ;

\ Appends ` x AS vK` for each projected variable r binds, K its name's
\ variable in frame into, counted a read at the name's node; answers them:
\ r's own bindings where AS-BOUND?, which the caller then owns, else copies.
: +PROJECTED ( ^plan ^relation ^VEC:vector<n> n ^rel
      nullable<VEC:vector<^item>> -- ^VEC:vector<binding> )
   {: plan r:^ names:^ into:n v:^ late :}
   r RELATION-BINDINGS @ {: bs:^ :}
   plan bs VAR-PLACES {: at:^ :}
   plan bs at names into late AS-BOUND? {: own:bool :}
   own if bs else plan names VEC:COUNT NEW-BINDINGS then {: cols:^ :}
   plan PLAN-NODE @ {: was:n :}
   names VEC:COUNT 0 ?do
      names i VEC:AT @ {: node:n :}
      node plan PLAN-NODE !
      at plan node VAR VAR-PLACE {: k:n :}
      k -1 > if
         own if bs k VEC:AT else
            bs k VEC:AT cols COPY-BINDING cols LAST
         then {: c:^ :}
         plan node into VAR-IN >U32 c BINDING-VAR !
         own if i 0<> else cols VEC:COUNT 1 > then
         if v s" ," +SQL then
         plan v c c BINDING-SHAPE @ +COLUMN
      then
   loop  was plan PLAN-NODE !  cols ;

\ Appends ` x AS vK` for each binding of r the items read that cols
\ lacks, and adds it to cols: the items join after the slice.
: +CARRIED-COLUMNS ( ^plan ^relation nullable<VEC:vector<^item>>
      ^VEC:vector<binding> ^rel -- )
   {: plan r:^ given cols:^ v:^ :}
   given MATCH nullable none OF exit ENDOF some OF ENDOF ;MATCH {: late:^ :}
   late VEC:COUNT 0= if exit then
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan NEW-MARKS
   plan late +AFTER-SLICE-READS
   r RELATION-BINDINGS @ {: bs:^ :}
   bs VEC:COUNT 0 ?do
      bs i VEC:AT {: b:^ :} b BINDING-VAR @ {: var:n :}
      plan var LIVE? cols var FIND-VAR 0< and if
         b cols COPY-BINDING cols LAST {: c:^ :}
         cols VEC:COUNT 1 > if v s" ," +SQL then
         plan v c c BINDING-SHAPE @ +COLUMN
      then
   loop work mark ARENA:CUT ;

\ s's projected solutions made distinct and what orders them, by ORDER BY's
\ conditions ms.
: DISTINCT-ORDERED ( ^plan n ^relation ^VEC:vector<n> ^VEC:vector<n>
      -- ^relation ^VEC:vector<order-key> )
   {: plan query:n s:^ names:^ ms:^ :}
   plan TREE query ORDER-NAMED? if
      plan s names plan AL 0 [type] order-key VEC:NEW DISTINCT-SQL drop
         {: d:^ :}
      d plan d ms ORDER-KEYS exit
   then
   plan s names plan s ms ORDER-KEYS DISTINCT-SQL ;

\ Closes the table t opens; a query, left open, that sorts its rows as t did.
: ABOVE-SORT ( ^plan ^rel ^VEC:vector<order-key> -- ^rel )
   {: plan t:^ keys:^ :}
   t s" )" +SQL  plan NEW-SQL {: v:^ :}
   v s" (SELECT x.* FROM " +SQL v t +REL v s"  AS x" +SQL v keys +ORDER v ;

\ Whether the query's aggregates group every solution as one.
: KEYLESS? ( ^syntax n -- bool )
   {: state query:n :}
   state query QUERY-AGGREGATES 0<> state query GROUP-BY-NODE 0= and ;

\ r's solutions projected to names, a derived table in frame into, sorted and
\ sliced, with its tables, whether PostgreSQL scans it whole, whether it never
\ pulls it up and its keys, its columns where read; native where native. The
\ columns may be the bindings of the relation r's groups make, r's own
\ included: the caller's.
: SELECTED ( ^plan n ^relation n nullable<VEC:vector<^item>> ^VEC:vector<n>
      bool -- ^rel ^VEC:vector<binding> n bool bool ^VEC:vector<order-key> )
   {: plan query:n r:^ into:n late names:^ read:bool :}
   plan query r +CELL-BINDINGS
   plan query r GROUPS {: s:^ :}
   plan plan TREE query NODE-D@ ORDER-CONDITIONS {: ms:^ :}
   plan PLAN-FROM-SCREEN @ {: first:n :}
   plan query GROUPS? if
      plan PLAN-SCREENS @ VEC:COUNT plan PLAN-FROM-SCREEN !
   then
   plan query s EXTEND  first plan PLAN-FROM-SCREEN !
   plan TREE query NODE-FLAGS@ F-DISTINCT and 0<> {: distinct:bool :}
   distinct if
      plan query s names ms DISTINCT-ORDERED
   else s plan s ms ORDER-KEYS then {: d:^ keys:^ :}
   plan d query KEYS-GROUPED? keys VEC:COUNT 0<> and plan TREE query SLICED? and
      {: grouped:bool :}
   plan NEW-SQL {: v:^ :}
   v s" (SELECT" +SQL
   plan d names into v late +PROJECTED {: cols:^ :}
   plan d late cols v +CARRIED-COLUMNS
   plan cols SQL-WIDTH read grouped or
   if keys VEC:COUNT else plan cols keys HIDDEN-KEYS then + CHECK-WIDTH
   read grouped or if plan cols keys v +SORT-COLUMNS then
   plan v d +FROM-WHERE v keys +ORDER
   \ With a scan slot open, one group's read stops early where each aggregate
   \ does; many groups' where a slice ends it and any sort is the groups' own.
   read plan PLAN-SCANS @ NULLABLE:SOME? and if
      plan TREE query KEYLESS? if plan EXTREMES? else
         plan TREE query SLICED? keys VEC:COUNT 0= grouped or and
      then {: stop:bool :}
      plan d stop FILL-SCANS
   then
   grouped if plan v keys ABOVE-SORT else v then {: t:^ :}
   plan query t SLICE-SQL
   t s" )" +SQL
   \ PostgreSQL pulls the table up unless it is distinct, sorts or slices;
   \ pulled up, a group or a FROM item of d it scans whole stays so.
   keys VEC:COUNT 0<> distinct or plan TREE query SLICED? or {: apart:bool :}
   apart if 1 else d RELATION-TABLES @ then {: tables:n :}
   apart plan query GROUPS? or {: kept:bool :}
   kept d RELATION-WHOLE? or {: whole:bool :}
   t cols tables whole kept keys ;

\ Each binding of cols becomes, in place, its column of the projection under
\ alias: its value alone where no late item joins it after the slice.
: READ-PROJECTION ( ^plan str ^VEC:vector<^item> ^VEC:vector<binding> -- )
   {: plan alias:str late:^ cols:^ :}
   late VEC:COUNT 0<> if plan alias cols RELABEL exit then
   cols VEC:COUNT 0 ?do plan cols i VEC:AT alias VALUE-READ loop ;

\ A statement whose document, its head (parameter k) and `]}}`, passes the
\ byte limit whatever it holds.
: OVERSIZE ( ^rel n n -- )
   {: v:^ k:n bytes:n :}
   v s" SELECT sparql.within(octet_length(" +SQL v k +PARAMETER
   v s" )+3," +SQL v bytes +INT v s" )::text" +SQL ;

\ The document: the head, the bindings joined by commas, and `]}}`; each
\ binding passes a running byte total through sparql.within.
: SELECT-SQL ( ^plan n ^relation -- ^rel )
   {: plan query:n r:^ :}
   plan query NAMES {: names:^ :}
   plan names HEAD-JSON {: head:str :}
   plan head STRING-PARAMETER {: ha:n :}
   head STR:LEN 3 + {: fixed:n :}
   plan PLAN-STORE @ STORE-LIMIT @ {: bytes:n :}
   plan NEW-SQL {: v:^ :}
   fixed bytes > if v ha bytes OVERSIZE v exit then
   plan PLAN-AFTER-SLICE @ {: late:^ :}
   plan query r plan PLAN-FRAME @ late NULLABLE:SOME names true SELECTED nip nip
      {: t:^ cols:^ tables:n keys:^ :}
   plan NEW-SQL {: from:^ :} plan NEW-CLAUSE {: where:^ :}
   plan NAMING-ALIAS {: alias:str :}  t from alias +AS-OF
   plan alias late cols READ-PROJECTION
   plan from where cols RELATION-OF {: p:^ :} tables p +TABLES
   plan PLAN-NODE @ {: was:n :} plan PLAN-FROM-SCREEN @ {: first:n :}
   plan PLAN-SCREENS @ VEC:COUNT plan PLAN-FROM-SCREEN !
   late VEC:COUNT 0 ?do
      late i VEC:AT @ {: it:^ :} plan it AT-ITEM
      \ Only OPTIONALs are set aside; path and bind items have no columns.
      it ITEM-COLUMNS @ MATCH nullable
         none OF ENDOF
         some OF {: cols:^ :}
            plan it NULLABLE:NONE 0 cols p OPTIONAL-JOIN
         ENDOF
      ;MATCH
   loop  was plan PLAN-NODE !  first plan PLAN-FROM-SCREEN !
   plan NEW-SQL {: row:^ :} plan p names row +OBJECT row s"  AS b" +SQL
   \ The keys themselves, not a row number of the slice: PostgreSQL 18 sorts
   \ such a number again where the join kept its order.
   keys VEC:COUNT 0 ?do
      row s" ," +SQL row alias +SQL row s" ." +SQL
      row keys i VEC:AT ORDER-KEY-SQL @ +REL
   loop
   plan NEW-SQL {: order:^ :} order keys +ORDER
   v s" SELECT " +SQL v ha +PARAMETER
   v s" ||coalesce(string_agg(r.b,','" +SQL v order +REL
   v s" ),'')||']}}' FROM (SELECT q.*,sparql.within(" +SQL v fixed 1- +INT
   v s" +sum(octet_length(q.b)+1) OVER (ROWS UNBOUNDED PRECEDING)," +SQL
   v bytes +INT v s" ) AS n FROM (SELECT " +SQL v row +REL
   \ OFFSET 0 keeps PostgreSQL from pulling q up, which would plan the
   \ object expression twice: in the window's sum and in the output.
   plan v p +FROM-WHERE v order +REL v s"  OFFSET 0) AS q" +TEXT
   \ PostgreSQL computes n, and so sparql.within, only where it is read.
   v order +REL v s" ) AS r WHERE r.n IS NOT NULL" +TEXT v ;

: ASK-SQL ( ^plan n ^relation -- ^rel )
   {: plan query:n r:^ :}
   plan query r GROUPS {: s:^ :}
   plan NEW-SQL {: v:^ :}
   v s" SELECT a.d FROM (SELECT " +SQL
   plan v s\" {\"head\":{},\"boolean\":" +TEXT-ARG
   v s" ||CASE WHEN EXISTS(SELECT" +SQL
   plan v s +FROM-WHERE
   \ EXISTS stops at its first row.
   plan PLAN-SCANS @ NULLABLE:SOME? if
      plan s plan TREE query KEYLESS? 0= plan EXTREMES? or FILL-SCANS
   then
   plan query v SLICE-SQL
   v s" ) THEN 'true}' ELSE 'false}' END AS d) AS a" +SQL
   v s"  WHERE sparql.within(octet_length(a.d)," +SQL
   v plan PLAN-STORE @ STORE-LIMIT @ +INT
   v s" ) IS NOT NULL" +SQL v ;

\ The query's group with its FILTERs. A statically empty group answers no
\ solution: its WHERE is false.
: SOLUTIONS ( ^plan n -- ^relation )
   {: plan query:n :}
   plan TREE {: state :}
   plan state query NODE-B@ NULLABLE:NONE CLOSED {: r:^ :}
   r RELATION-EMPTY? if
      plan r RELATION-WHERE @ plan TEXTS s" false" TEXT-REL +CONDITION
   then r ;

\ cols, read through t's CTE, copy nothing.
: SLICE-TABLE ( ^plan ^rel ^VEC:vector<binding> -- ^rel )
   {: plan t:^ cols:^ :}
   cols VEC:COUNT 0 ?do
      cols i VEC:AT {: b:^ :} plan PLAN-EMPTY @ b BINDING-SQL !
      false b BINDING-LITERAL! false b BINDING-WITNESSED!
      false b BINDING-INDEXED!
   loop
   plan t THROUGH-CTE ;

\ { SELECT ... }: its projection, a derived table, joins the group. It reads
\ no outer aggregate, and its variables are a frame of their own.
: SELECT-ITEM ( ^plan ^VEC:vector<item> n -- )
   {: plan items:^ query:n :}
   plan PLAN-SCREENS @ VEC:COUNT {: screens:n :}
   plan TABLE-MARK {: was:n added:n :}
   plan PLAN-FRAME @ {: outer:n :}
   plan PLAN-SCOPE @ {: scope :}
   plan PLAN-OUT @ {: out:^ :}
   plan PLAN-AGGREGATES @ {: as:^ :}
   plan PLAN-WHOLE @ {: whole:n :}
   plan PLAN-SELECTING @ {: selecting:n :}  query plan PLAN-SELECTING !
   plan AL 0 [type] aggregate-call VEC:NEW plan PLAN-AGGREGATES !
   1 plan PLAN-SERIAL +! plan PLAN-SERIAL @ plan PLAN-FRAME !
   plan EDGE-SELECT query NULLABLE:NONE NULLABLE:NONE PUSH-LEVEL
   plan PLAN-FROM-SCREEN @ {: first:n :}  screens plan PLAN-FROM-SCREEN !
   plan query plan query SOLUTIONS outer NULLABLE:NONE plan query NAMES false
      SELECTED drop {: t:^ cols:^ tables:n entire:bool kept:bool :}
   first plan PLAN-FROM-SCREEN !
   kept if cols KEPT-WHOLE then
   plan TREE query SLICED? if plan t cols SLICE-TABLE else t then {: table:^ :}
   \ A grouped query is never pulled up, so nothing outside reaches its
   \ unions' arms.
   plan query GROUPS? if plan PLAN-SCREENS @ screens VEC:RESIZE-N then
   plan POP-LEVEL  whole plan PLAN-WHOLE !  selecting plan PLAN-SELECTING !
   outer plan PLAN-FRAME ! scope plan PLAN-SCOPE !
   out plan PLAN-OUT ! as plan PLAN-AGGREGATES !
   plan items query plan table cols SUBSTITUTED cols tables false
   CHILD-ITEM  items dup VEC:COUNT 1- VEC:AT {: it:^ :}
   entire it ITEM-WHOLE !
   plan items was added plan query PLAIN-PATTERN? +TABLE-READS ;

\ The query's text, which the statement writes after the plan's CTEs.
: STATEMENT ( ^plan -- ^rel )
   {: plan :}
   plan TREE {: state :}
   state SYNTAX-ROOT @ {: query:n :}
   state query NODE-K {: kind:n :}
   plan EDGE-SELECT query NULLABLE:NONE NULLABLE:NONE PUSH-LEVEL
   \ A fixed read, counted first, so the solutions' gates weigh it.
   kind N-SELECT = if plan +READ then
   plan query SOLUTIONS {: r:^ :}
   kind N-SELECT = if plan query r SELECT-SQL
   else plan query r ASK-SQL then {: t:^ :}
   plan POP-LEVEL t ;

\ The values one solution builds hold at most so many times the store's
\ byte limit, shared among the query's value-building calls.
16 constant BUILT-LIMITS

: BUILDING-CALLS ( ^syntax -- n )
   {: state :}
   0 state SYNTAX-NODES @ SEG-COUNT 1 ?do
      state i BUILDS? if 1+ then
   loop ;

\ Each building call's share of the byte limit: BUILT-LIMITS limits over
\ the calls, at most one limit, computed so no product overflows a cell.
: CALL-SHARE ( n n -- n )
   {: bytes:n calls:n :}
   calls BUILT-LIMITS <= if bytes exit then
   bytes calls / BUILT-LIMITS *
   bytes calls mod BUILT-LIMITS * calls / + ;

\ Writes the columns from the first into v as `u.<col> AS c<n>`, n the
\ place, `, ` between two and a space after; none leaves `(SELECT FROM`, valid.
: FILL-READ-LIST ( ^rel nullable<read-column> -- )
   {: v:^ first :} 1 first begin MATCH nullable
      none OF drop exit ENDOF
      some OF {: n:n c:^ :}
         v s" u." +SQL v c READ-COLUMN-NAME @ +SQL v s"  AS c" +SQL v n +INT
         c READ-COLUMN-NEXT @ {: next :}
         v next NULLABLE:SOME? if s" , " else s"  " then +SQL
         n 1+ next
      ENDOF
   ;MATCH again ;

\ Writes fence g's columns into its list as `<col> AS c<n>`, n the place, each
\ after `, `, the first after a space where g has no own columns.
: FILL-FENCE-LIST ( ^kept-fence -- )
   {: g:^ :} g KEPT-FENCE-READS @ {: r:^ :} r ROWS-READ-LIST @ {: v:^ :}
   1 r ROWS-READ-FIRST @ begin MATCH nullable
      none OF drop exit ENDOF
      some OF {: n:n c:^ :}
         v n 1 = g KEPT-FENCE-OWN @ 0= and if s"  " else s" , " then +SQL
         v c READ-COLUMN-NAME @ +SQL v s"  AS c" +SQL v n +INT
         n 1+ c READ-COLUMN-NEXT @
      ENDOF
   ;MATCH again ;

\ Writes each fence's columns, from first on, into its list.
: FILL-FENCE-LISTS ( nullable<kept-fence> -- )
   begin MATCH nullable
      none OF exit ENDOF
      some OF {: g:^ :} g FILL-FENCE-LIST g KEPT-FENCE-NEXT @ ENDOF
   ;MATCH again ;

\ Writes each rows read's and fence's columns into its list.
: FILL-READ-LISTS ( ^plan -- )
   dup PLAN-FENCES @ FILL-FENCE-LISTS
   PLAN-ROWS-READS @ begin MATCH nullable
      none OF exit ENDOF
      some OF {: r:^ :}
         r ROWS-READ-LIST @ r ROWS-READ-FIRST @ FILL-READ-LIST
         r ROWS-READ-NEXT @
      ENDOF
   ;MATCH again ;

\ The statement: the WITH of the read CTEs from first on, if any, then t.
: WITH-REL ( ^plan nullable<cte> ^rel -- ^rel )
   {: plan first t:^ :}
   first MATCH nullable
      none OF t ENDOF
      some OF drop plan PLAN-STATEMENT @ NEW-REL dup first +WITH dup t +REL ENDOF
   ;MATCH ;

\ Copies the text: the query's arenas end before the records do.
: PARAMETER+ ( str u32 ^VEC:vector<PG:parameter> -- )
   {: text:str oid:u32 params:^ :}
   params VEC:ALLOCATOR text STR:LEN ALLOC:BYTES {: p:^ len:n :}
   text STR:DATA p len BYTE-COPY
   oid p len >str OPTION:SOME PG-PARAMETER:MAKE params VEC:PUSH ! ;

\ Parameter k's constant's JSON text. A kept constant with neither copy nor
\ store text is written again: a copy kept per constant would pass 1 MiB.
: CONSTANT-JSON ( ^plan n -- str )
   {: plan k:n :}
   plan k PARAMETER-TEXT {: had:str :}
   had STR:LEN 0<> if had exit then
   plan k PARAMETER-NODE {: node:n :}
   plan node KEPT-TERM {: kept:n :}
   kept 0< if plan node TERM-JSON exit then
   plan kept KEPT-TEXT {: s:str has:bool :}
   has if s else plan node TERM-JSON then ;

: SEND-PARAMETER ( ^plan n ^VEC:vector<PG:parameter> -- )
   {: plan k:n params:^ :}
   plan k PARAMETER-NODE {: node:n :}
   node 0 > if plan k CONSTANT-JSON JSONB-OID
   else plan k PARAMETER-TEXT
      node 0< if UNKNOWN-OID else TEXT-OID then
   then
   params PARAMETER+ ;

\ Pushes to params each parameter the statement reads, $1 first, then appends
\ it with the CTEs and `lookup` joins it reads; no arena is taken from after.
: EMIT-PLAN ( ^plan ^store ^VEC:vector<^VEC:vector<member>>
   nullable<VEC:vector<nullable<VEC:vector<nullable<fan>>>>> ^VEC:vector<u8>
   ^VEC:vector<PG:parameter> -- )
   {: plan:^ store:^ members:^ fans sql:^ params :}
   plan TREE {: state :}
   state SYNTAX-ARENA @ ARENA:ALLOCATOR {: al:^ :}
   state SYNTAX-NODES @ SEG-COUNT {: nodes:n :}
   al nodes [type] u16 VEC:NEW-N plan PLAN-NUMBERS !
   al nodes [type] u16 VEC:NEW-N plan PLAN-KEPT-PLACES !
   al 0 [type] u32 VEC:NEW plan PLAN-KEPT !
   al 0 [type] nullable<VEC:vector<u32>> VEC:NEW plan PLAN-PLACES !
   al 16 [type] u32 VEC:NEW plan PLAN-HEADS-OF-FITS !
   al 0 [type] fit VEC:NEW plan PLAN-FITS !
   al 0 [type] u32 VEC:NEW plan PLAN-FIT-RECORDS !
   store plan PLAN-STORE ! al plan PLAN-AL !
   members plan PLAN-MEMBERS !  fans plan PLAN-FANS !
   store STORE-LIMIT @ state BUILDING-CALLS CALL-SHARE
      plan PLAN-SHARE !
   al plan PLAN-SPARE REUSING-ALLOCATOR {: lasting:^ :}
   lasting NEW-CTES plan PLAN-CTES ! lasting NEW-TEXTS plan PLAN-TEXTS !
   plan PLAN-CTES @ plan PLAN-HOME !
   plan TEXTS plan PLAN-STATEMENT ! plan TEXTS plan PLAN-LEAVES !
   plan NEW-SQL plan PLAN-EMPTY !
   al [type] binding ALLOC:NEW plan PLAN-COLUMN !
   state SYNTAX-ARENA @ NEW-WRITER plan PLAN-WRITER !
   al SEG-NEW plan PLAN-ARGUMENTS !
   al SEG-NEW plan PLAN-TEXTED !
   al state NEW-VARIABLES plan PLAN-VARIABLES !
   al state NEW-HEADS plan PLAN-HEADS !
   NULLABLE:NONE plan PLAN-OUTER ! s" " plan PLAN-ROW !
   NULLABLE:NONE plan PLAN-OUTER-GATES !
   FOLDING-OUTSIDE plan PLAN-FOLDING !  NULLABLE:NONE plan PLAN-FINDERS !
   NULLABLE:NONE plan PLAN-TESTING !  NULLABLE:NONE plan PLAN-REGION !
   NULLABLE:NONE plan PLAN-FILTERING !  NULLABLE:NONE plan PLAN-ANCHOR !
   NULLABLE:NONE plan PLAN-UNIONS ! NULLABLE:NONE plan PLAN-LEAF-REGION !
   al 0 [type] aggregate-call VEC:NEW plan PLAN-AGGREGATES !
   al 0 [type] nest-set VEC:NEW plan PLAN-NESTS !
   al 0 [type] u8 VEC:NEW plan PLAN-KEY-NAME !
   al 0 [type] u8 VEC:NEW plan PLAN-KNOWN-TEXT !
   plan PLAN-STRINGS {: strings:^ :}
   strings state SYNTAX-ARENA @ 16 MAP:HASH-KEY INTERNS-INIT
   al 0 [type] datatype-member VEC:NEW plan PLAN-DATATYPE-MEMBERS !
   NULLABLE:NONE plan PLAN-GATHERED !
   NULLABLE:NONE plan PLAN-GATHERED-INDEX !
   NULLABLE:NONE plan PLAN-ROWS-READS !  NULLABLE:NONE plan PLAN-FENCES !
   NULLABLE:NONE plan PLAN-SCANS !
   al store STORE-CALLS @ VEC:COUNT [type] call-read VEC:NEW-N plan PLAN-CALLS !
   al store STORE-HEADS @ VEC:COUNT [type] nullable<cte> VEC:NEW-N
   plan PLAN-HEAD-CTES !
   al [type] condition ALLOC:NEW {: no:^ :}
   plan TEXTS s" false" TEXT-REL {: f:^ :}
   f no CONDITION-SQL !  plan f REL-HASH no CONDITION-DIGEST !
   no plan PLAN-FALSE !
   al 0 [type] node-set VEC:NEW plan PLAN-SETS !
   al 0 [type] node-test VEC:NEW plan PLAN-TESTS !
   al 0 [type] ^data-set VEC:NEW plan PLAN-DATA-SETS !
   al 0 [type] n VEC:NEW plan PLAN-EQ-LISTS !
   al 0 [type] ^walk VEC:NEW plan PLAN-WALKS !
   al 0 [type] ^spread VEC:NEW plan PLAN-SPREADS !
   al 0 [type] ^item VEC:NEW plan PLAN-AFTER-SLICE !
   al 0 [type] merged VEC:NEW plan PLAN-MERGES !
   NULLABLE:NONE plan PLAN-MERGE-INDEX !
   al 0 [type] n VEC:NEW plan PLAN-LINKS !  0 plan PLAN-STAMP !
   NULLABLE:NONE plan PLAN-SUBSTITUTION !
   INDEXES plan PLAN-FRESH !  NULLABLE:NONE plan PLAN-LATER !
   al NEW-CURSORS plan PLAN-CURSORS !
   al 0 [type] level VEC:NEW plan PLAN-LEVELS !  0 plan PLAN-STEPS !
   al 0 [type] screen VEC:NEW plan PLAN-SCREENS !  -1 plan PLAN-OWNER !
   al 0 [type] nullable<VEC:vector<n>> VEC:NEW plan PLAN-AFTERS !
   -1 plan PLAN-WHOLE !
   NULLABLE:NONE plan PLAN-LOWER !  NULLABLE:NONE plan PLAN-UPPER !
   NULLABLE:NONE plan PLAN-SELECT !  NULL-PTR plan PLAN-TRACKED !
   NULLABLE:NONE plan PLAN-READ-INDEX !  NULLABLE:NONE plan PLAN-COUNTS !
   NULLABLE:NONE plan PLAN-LOOP !
   NULLABLE:NONE plan PLAN-COLLECTED !
   NULLABLE:NONE plan PLAN-GRAPHS !
   0 plan PLAN-GRAPH-STAMP !
   lasting 0 [type] ^late-join VEC:NEW
   plan PLAN-LATE-JOINS !
   NULLABLE:NONE plan PLAN-LATE-INDEX !
   NULLABLE:NONE plan PLAN-OWN-JOINS !
   NULLABLE:NONE plan PLAN-FACTS !
   plan STATEMENT {: t:^ :}
   plan FILL-READ-LISTS
   plan PLAN-CTES @ {: ctes:^ :}  ctes UNREAD-CTES
   plan PLAN-LATE-JOINS @ {: lates:^ :}
   \ Emptied first: MARK-NEEDS walks a filled slot's text as read.
   lates VEC:COUNT 0 ?do lates i VEC:AT @ UNLINK-JOIN loop
   t MARK-NEEDS
   plan ctes CTES-FIRST @ t WITH-REL {: r:^ :}
   lasting plan PLAN-ARGUMENTS @ SEG-COUNT [type] u16 VEC:NEW-N {: map:^ :}
   r map MARK-REL {: len:n :}
   sql VEC:COUNT {: at:n :}  sql at len + VEC:RESERVE-N
   map VEC:COUNT 0 ?do
      map i VEC:AT @ 0<> if plan i 1+ params SEND-PARAMETER then
   loop
   sql r WRITE-REL
   sql VEC:BYTES at STR-SKIP map RENUMBER {: n:n :}  sql at n + VEC:RESIZE-N ;

\ Answers -1, or past the arena's limit the token of the node whose compile
\ ran.
: EMIT ( ^syntax ^store ^VEC:vector<^VEC:vector<member>>
   nullable<VEC:vector<nullable<VEC:vector<nullable<fan>>>>> ^VEC:vector<u8>
   ^VEC:vector<PG:parameter> gating -- n )
   {: state store:^ members:^ fans sql:^ params g:gating :}
   state SYNTAX-ARENA @ ARENA:ALLOCATOR [type] plan ALLOC:NEW {: plan:^ :}
   state plan PLAN-SYNTAX !  state SYNTAX-ROOT @ plan PLAN-NODE !
   g plan PLAN-GATING !  state SYNTAX-EXISTS @ plan PLAN-EXISTS !
   [: plan store members fans sql params EMIT-PLAN -1 ;]
   [: state plan PLAN-NODE @ NODE-TOKEN@ ;] UNDER-LIMIT ;

: INSTALL-EMIT ( -- )
   ['] GROUP is GROUP-SQL ['] SELECT-ITEM is SUBQUERY-ITEM ;

INSTALL-EMIT

\ Emits a fork of the query, gated or not, on the store and the keys text's
\ members, the scratch cut back to its mark once they are read.
: EMIT-FORK ( ^syntax ^store str ^VEC:vector<u8>
      ^VEC:vector<PG:parameter> n gating -- n )
   {: state:^ store:^ keys:str sql:^ params scratch:n g:gating :}
   state SYNTAX-WORK @ {: work:^ :}
   state SYNTAX-FORK {: fork:^ :}
   keys store state SYNTAX-ARENA @ work READ-MEMBERS {: members:^ fans :}
   work scratch ARENA:CUT
   fork store members fans sql params g EMIT ;

\ EMIT-FORK; past the limit before there is a plan, the query's token.
: COMPILE-FORK ( ^syntax ^store str ^VEC:vector<u8>
      ^VEC:vector<PG:parameter> n gating -- n )
   {: state:^ store:^ keys:str sql:^ params scratch:n g:gating :}
   [: state store keys sql params scratch g EMIT-FORK ;]
   [: state state SYNTAX-ROOT @ NODE-TOKEN@ ;] UNDER-LIMIT ;

\ Rejects the query, its compile past MOST-MAPPED, at decoded offset n's token.
: TOO-LARGE ( ^syntax n -- )
   MAPPED-TEXT
   s" split the query, or state predicates so that fewer sources match"
   REJECT-TOKEN ;

\ Cuts params back to its first `had`, freeing the texts of the others.
: CUT-PARAMETERS ( ^VEC:vector<PG:parameter> n -- )
   {: params:^ had:n :}
   params VEC:COUNT had ?do
      params i VEC:AT @ PG-PARAMETER:UNMAKE {: value:option<str> :} drop
      value MATCH option
         none OF ENDOF
         some OF STR:DATA params VEC:ALLOCATOR swap ALLOC:FREE ENDOF
      ;MATCH
   loop  params had VEC:RESIZE-N ;

\ COMPILE-FORK gated; past MOST's reads or MOST-MAPPED, everything cut back to
\ the marks and COMPILE-FORK ungated: a gate never rejects what fits without it.
: GATED-FORK ( ^syntax ^store str ^VEC:vector<u8> ^VEC:vector<PG:parameter>
      n n n n -- n )
   {: state:^ store:^ keys:str sql:^ params scratch:n at:n sql-had:n
      params-had:n :}
   [: state store keys sql params scratch GATING-GATED COMPILE-FORK ;] catch
   {: rc:n :}
   rc 0= if dup 0< if exit then then
   drop rc 0<> rc E-READS <> and if rc throw then
   state SYNTAX-WORK @ scratch ARENA:CUT  state SYNTAX-ARENA @ at ARENA:CUT
   sql sql-had VEC:RESIZE-N  params params-had CUT-PARAMETERS
   state store keys sql params scratch GATING-UNGATED COMPILE-FORK ;

\ Compiles in frames of the query's arena and scratch, both cut on return, so
\ sql and params live elsewhere; past MOST-MAPPED it leaves them as they were.
: COMPILE-IN ( ^syntax ^store str ^VEC:vector<u8> ^VEC:vector<PG:parameter>
      -- )
   {: state:^ store:^ keys:str sql:^ params :}
   state SYNTAX-ARENA @ {: arena:^ :}
   state SYNTAX-WORK @ {: work:^ :}
   arena ARENA:MARK {: at:n :}
   work ARENA:MARK {: scratch:n :}
   sql VEC:COUNT {: sql-had:n :}  params VEC:COUNT {: params-had:n :}
   arena MOST-MAPPED ARENA:LIMIT!
   [: state store keys sql params scratch at sql-had params-had GATED-FORK ;]
   [: arena 0 ARENA:LIMIT!  work scratch ARENA:CUT  arena at ARENA:CUT ;]
   finally {: token:n :}
   token 0< if exit then
   sql sql-had VEC:RESIZE-N  params params-had CUT-PARAMETERS
   state token TOO-LARGE ;

;package
