\ emit.f - a parsed query compiled to one PostgreSQL statement on the native
\ columns the store describes. Its parameters are the query's constants and
\ names and the strings of the store's `rows` calls; no query text enters the
\ statement.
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

require src/lib/sparql/parse.f
require src/lib/sparql/expression.f
require src/lib/sparql/validate.f
require src/lib/sparql/store.f
require src/lib/json/write.f
require src/lib/map.f
require src/lib/sparql/syntax.f
require src/lib/sparql/segs.f
require src/lib/vector.f
require src/lib/sparql/statement.f
require src/lib/sparql/region.f
require src/lib/sparql/write.f
require src/lib/sparql/emit-plan.f
require src/lib/sparql/emit-parameter.f
require src/lib/sparql/emit-binding.f
require src/lib/pg-parameter.f
require src/lib/sparql/emit-candidate.f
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

\ Whether ORDER BY's keys read the solutions SELECT's expressions extend,
\ as the projection does, not DISTINCT's groups.
: KEYS-OVER-SOLUTIONS? ( ^plan n -- bool )
   {: plan query:n :}
   plan TREE {: state :}
   state query NODE-FLAGS@ F-DISTINCT and 0=  state query ORDER-NAMED? 0= or ;

\ In the work arena, the nodes that read SELECT's solutions once its expressions
\ are written: its names, then ORDER BY's conditions ms.
: NAME-READS ( ^plan n ^VEC:vector<n> -- ^VEC:vector<n> )
   {: plan query:n ms:^ :}
   plan TREE {: state :}
   plan WORK-AL 0 [type] n VEC:NEW {: ns:^ :}
   state query QUERY-NAMES begin dup 0<> while
      {: list:n :} state list NODE-A@ ns VEC:PUSH !  state list NODE-B@
   repeat drop
   plan query KEYS-OVER-SOLUTIONS? if
      ms VEC:COUNT 0 ?do ms i VEC:AT @ ns VEC:PUSH ! loop
   then ns ;

\ In the work arena, SELECT's expressions read after, but bare variables, then
\ the nodes ns; and in order the variable each bare one read after copies.
\ The query's level keeps its cell, which the WHERE's fold reads after this.
: PROJECTION-READS ( ^plan n ^VEC:vector<n> -- ^VEC:vector<n> ^VEC:vector<n> )
   {: plan query:n ns:^ :}
   plan TREE {: state :}
   plan WORK-AL 0 [type] n VEC:NEW {: es:^ :}
   plan WORK-AL 0 [type] n VEC:NEW {: copies:^ :}
   plan PLAN-NODE @ {: was:n :}
   plan TOP-LEVEL {: l:^ :} l LEVEL-CELL @ {: cell:n :}
   l LEVEL-ARMS @ {: arms:bool :}
   state query NODE-A@ begin dup 0<> while
      {: list:n :} state list NODE-A@ {: e:n :}
      state e NODE-K N-ALIAS = if
         e plan PLAN-NODE !  list plan TOP-CELL!
         plan NULL-PTR state e NODE-B@ NAME-READ-AFTER? if
            state e NODE-A@ {: v:n :}
            state v VARIABLE? if v copies else e es then VEC:PUSH !
         then
      then
      state list NODE-B@
   repeat drop  was plan PLAN-NODE !  cell l LEVEL-CELL !  arms l LEVEL-ARMS !
   ns VEC:COUNT 0 ?do ns i VEC:AT @ es VEC:PUSH ! loop  es copies ;

\ In the work arena, the nodes reads then the copies from the kth on, those
\ not yet bound, each a read of the variable it copies; reads if none is left.
: AND-LATER ( ^plan ^VEC:vector<n> ^VEC:vector<n> n -- ^VEC:vector<n> )
   {: plan reads:^ copies:^ k:n :}
   copies VEC:COUNT k = if reads exit then
   plan WORK-AL 0 [type] n VEC:NEW {: fs:^ :}
   reads VEC:COUNT 0 ?do reads i VEC:AT @ fs VEC:PUSH ! loop
   copies VEC:COUNT k ?do copies i VEC:AT @ fs VEC:PUSH ! loop fs ;

\ A grouping reads the WHERE's solutions by its keys and aggregates' arguments,
\ else the projection does, a copy read after as the variable it copies.
: NEW-SOLUTION-READS ( ^plan n -- ^solution-reads )
   {: plan query:n :}
   plan TREE {: state :}
   plan WORK-AL [type] solution-reads ALLOC:NEW {: sr:^ :}
   plan WORK-AL 0 [type] n VEC:NEW {: none:^ :}
   none sr SOLUTION-READS-CONDITIONS !  none sr SOLUTION-READS-NAMES !
   none sr SOLUTION-READS-PROJECTION !  none sr SOLUTION-READS-COPIES !
   state query NODE-K N-SELECT = if
      plan state query NODE-D@ ORDER-CONDITIONS {: ms:^ :}
      plan query ms NAME-READS {: names:^ :}
      plan query names PROJECTION-READS {: reads:^ copies:^ :}
      ms sr SOLUTION-READS-CONDITIONS !  names sr SOLUTION-READS-NAMES !
      reads sr SOLUTION-READS-PROJECTION !  copies sr SOLUTION-READS-COPIES !
   then
   plan query GROUPS? if
      plan WORK-AL 0 [type] n VEC:NEW {: gs:^ :}
      state query GROUP-BY-NODE {: by:n :}
      by 0<> if by gs VEC:PUSH ! then
      state query QUERY-AGGREGATES begin dup 0<> while
         {: list:n :} state list NODE-A@ gs VEC:PUSH !  state list NODE-B@
      repeat drop gs
   else
      plan sr SOLUTION-READS-PROJECTION @ sr SOLUTION-READS-COPIES @ 0 AND-LATER
   then sr SOLUTION-READS-AFTER ! sr ;

\ SELECT's expressions in order, one extension, so a later one reads an
\ earlier one's variable; r's bindings get room first, so no BIND moves them.
: EXTEND ( ^plan n ^relation -- )
   {: plan query:n r:^ :}
   plan TREE {: state :}
   plan AL 0 [type] n VEC:NEW {: filters:^ :}
   r RELATION-BINDINGS @ {: bs:^ :}
   bs  bs VEC:COUNT plan query EXPRESSION-COUNT +  MOST min  VEC:RESERVE
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan PLAN-SOLUTION-READS @ {: sr:^ :}
   sr SOLUTION-READS-NAMES @ {: names:^ :}
   sr SOLUTION-READS-PROJECTION @ {: reads:^ :}
   sr SOLUTION-READS-COPIES @ {: copies:^ :}
   plan PLAN-NODE @ {: was:n :}
   plan r NEW-EXTENSION {: ext:^ :}
   0 state query NODE-A@ begin dup 0<> while
      {: bound:n list:n :} state list NODE-A@ {: e:n :}
      list plan TOP-CELL!
      state e NODE-K N-ALIAS = if
         e plan PLAN-NODE !
         plan NULL-PTR r e filters plan reads copies bound AND-LATER ext +ALIAS
         bound copies VEC:COUNT < if
            copies bound VEC:AT @ state e NODE-A@ =
         else false then
         if bound 1+ else bound then
      else bound then
      state list NODE-B@
   repeat 2drop  plan r ext true CLOSE-VOLATILE  plan r ext CLOSE-LATERAL
   \ The expressions wrote what they read, so only the names' and ORDER BY's
   \ reads count here.
   plan r names names NAME-REREAD  work mark ARENA:CUT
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
   plan AL state list LIST-LENGTH [type] n VEC:NEW {: names:^ :}
   list names VEC:COUNT 0 ?do
      {: l:n :} state l NODE-A@ names i VEC:AT !
      state l NODE-B@
   loop drop names ;

\ The document before its first binding.
: HEAD-JSON ( ^plan ^VEC:vector<n> -- str )
   {: plan names:^ :}
   plan plan WRITER
   JSON:WRITE-OBJECT-START s" head" JSON:WRITE-KEY
   JSON:WRITE-OBJECT-START s" vars" JSON:WRITE-KEY JSON:WRITE-ARRAY-START
   names VEC:COUNT 0 ?do
      i 0<> if JSON:WRITE-COMMA then
      plan TREE names i VEC:AT @ TEXT$ JSON:WRITE-STRING
   loop
   JSON:WRITE-ARRAY-END JSON:WRITE-OBJECT-END JSON:WRITE-COMMA
   s" results" JSON:WRITE-KEY JSON:WRITE-OBJECT-START
   s" bindings" JSON:WRITE-KEY JSON:WRITE-ARRAY-START WRITER$ ;

\ Whether a projected variable is maybe bound.
: MAYBE? ( ^plan ^VEC:vector<binding> ^VEC:vector<n> -- bool )
   {: plan bs:^ names:^ :}
   names VEC:COUNT 0 ?do
      bs plan names i VEC:AT @ VAR FIND-VAR {: k:n :}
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
   plan bs names MAYBE? {: maybe:bool :}
   maybe if v s" jsonb_strip_nulls(" +SQL else v s" (" +SQL then
   v s" jsonb_build_object(" +SQL
   0 names VEC:COUNT 0 ?do
      names i VEC:AT @ {: node:n :}
      bs plan node VAR FIND-VAR {: k:n :}
      k -1 > if
         dup v swap +NEXT-PAIR 1+
         plan v plan TREE node TEXT$ +TEXT-ARG v s" ," +SQL
         plan v bs k VEC:AT +TERM
      then
   loop drop v s" ))::text" +SQL ;

\ The projected columns, native where native, made distinct by GROUP BY; with
\ keys each keeps its first place under them, column i, the key answered.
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
   names VEC:COUNT 0 ?do
      bs plan names i VEC:AT @ VAR FIND-VAR {: k:n :}
      k -1 > if
         bs k VEC:AT {: b:^ :}
         inner s" ," +SEP plan inner b b BINDING-SHAPE @ +COLUMN
         cols s" ," +SEP cols s" p." b +COLUMN-NAMES
         b ds COPY-BINDING plan ds LAST alias COLUMN-READ
      then
   loop
   ds VEC:COUNT d RELATION-GROUPED !
   d RELATION-FROM @ {: from:^ :}
   from s" (SELECT " +TEXT from cols +REL
   keys VEC:COUNT 0<> if
      cols EMPTY? 0= if from s" ," +TEXT then
      from s" min(p.i) AS i" +TEXT
      inner s" ," +SEP inner s"  row_number() OVER (ORDER BY " +SQL
      inner keys +KEY-LIST inner s" ) AS i" +SQL
   then
   from s"  FROM (SELECT" +TEXT from inner +REL
   plan from r +FROM-WHERE from s" ) AS p" +TEXT
   cols EMPTY? 0= if
      from s"  GROUP BY " +TEXT from cols +REL
   else from s"  HAVING count(*)>0" +TEXT then
   from s" ) AS " +TEXT from alias +TEXT
   keys VEC:COUNT 0= if d keys exit then
   plan NEW-SQL {: c:^ :} c alias +SQL c s" .i" +SQL
   plan AL 0 [type] order-key VEC:NEW {: place:^ :}
   place c s" " +ORDER-KEY d place ;

\ Appends ` x AS vK` for each projected variable r binds, K its name's
\ variable in frame into, counted a read at the name's node; answers them.
: +PROJECTED ( ^plan ^relation ^VEC:vector<n> n ^rel
      -- ^VEC:vector<binding> )
   {: plan r:^ names:^ into:n v:^ :}
   r RELATION-BINDINGS @ {: bs:^ :}
   plan names VEC:COUNT NEW-BINDINGS {: cols:^ :}
   plan PLAN-NODE @ {: was:n :}
   names VEC:COUNT 0 ?do
      names i VEC:AT @ {: node:n :}
      node plan PLAN-NODE !
      bs plan node VAR FIND-VAR {: k:n :}
      k -1 > if
         bs k VEC:AT cols COPY-BINDING cols LAST {: c:^ :}
         plan node into VAR-IN c BINDING-VAR !
         cols VEC:COUNT 1 > if v s" ," +SQL then
         plan v c c BINDING-SHAPE @ +COLUMN
      then
   loop  was plan PLAN-NODE !  cols ;

\ Appends ` x AS vK` for each binding of r the items read that cols
\ lacks, and adds it to cols: the items join after the slice.
: +CARRIED-COLUMNS ( ^plan ^relation ^VEC:vector<^item>
      ^VEC:vector<binding> ^rel -- )
   {: plan r:^ late:^ cols:^ v:^ :}
   late LEN 0= if exit then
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

\ r's solutions projected to names, a derived table in frame into, native
\ where native, sorted and sliced, and the keys, its columns where read.
: SELECTED ( ^plan n ^relation n ^VEC:vector<^item> ^VEC:vector<n> bool
      -- ^rel ^VEC:vector<binding> ^VEC:vector<order-key> )
   {: plan query:n r:^ into:n late:^ names:^ read:bool :}
   plan query r +CELL-BINDINGS
   plan query r GROUPS {: s:^ :}
   plan PLAN-SOLUTION-READS @ SOLUTION-READS-CONDITIONS @ {: ms:^ :}
   plan query s EXTEND
   plan TREE query NODE-FLAGS@ F-DISTINCT and 0<> {: distinct:bool :}
   distinct if
      plan query s names ms DISTINCT-ORDERED
   else s plan s ms ORDER-KEYS then {: d:^ keys:^ :}
   plan d query KEYS-GROUPED? keys VEC:COUNT 0<> and plan query SLICED? and
      {: grouped:bool :}
   plan NEW-SQL {: v:^ :}
   v s" (SELECT" +SQL
   plan d names into v +PROJECTED {: cols:^ :}
   plan d late cols v +CARRIED-COLUMNS
   read grouped or if plan cols keys v +SORT-COLUMNS then
   plan v d +FROM-WHERE v keys +ORDER
   grouped if plan v keys ABOVE-SORT else v then {: t:^ :}
   plan query t SLICE-SQL
   t s" )" +SQL
   t cols keys ;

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
   plan query r plan PLAN-FRAME @ late names true SELECTED
      {: t:^ cols:^ keys:^ :}
   plan NEW-SQL {: from:^ :} plan NEW-CLAUSE {: where:^ :}
   plan NAMING-ALIAS {: alias:str :}  t from alias +AS-OF
   plan alias late cols READ-PROJECTION
   plan from where cols RELATION-OF {: p:^ :}
   plan PLAN-NODE @ {: was:n :}
   late VEC:COUNT 0 ?do
      late i VEC:AT @ {: it:^ :} plan it AT-ITEM  plan it p OPTIONAL-JOIN
   loop  was plan PLAN-NODE !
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
   plan state query NODE-B@ NULL-PTR CLOSED {: r:^ :}
   r RELATION-EMPTY? if
      plan r RELATION-WHERE @ plan TEXTS s" false" TEXT-REL +CONDITION
   then r ;

\ cols, read through t's CTE, copy nothing.
: SLICE-TABLE ( ^plan ^rel ^VEC:vector<binding> -- ^rel )
   {: plan t:^ cols:^ :}
   cols VEC:COUNT 0 ?do
      cols i VEC:AT {: b:^ :} plan PLAN-EMPTY @ b BINDING-SQL !
      false b BINDING-LITERAL! false b BINDING-WITNESSED!
   loop
   plan t THROUGH-CTE ;

\ { SELECT ... }: its projection, a derived table, joins the group. It reads
\ no outer aggregate, and its variables are a frame of their own.
: SELECT-ITEM ( ^plan ^VEC:vector<item> n -- )
   {: plan items:^ query:n :}
   plan PLAN-FRAME @ {: outer:n :}
   plan PLAN-SCOPE @ {: scope :}
   plan PLAN-OUT @ {: out:^ :}
   plan PLAN-AGGREGATES @ {: as:^ :}
   plan PLAN-WHOLE @ {: whole:n :}
   plan PLAN-SOLUTION-READS @ {: reads:^ :}
   plan AL 0 [type] aggregate VEC:NEW plan PLAN-AGGREGATES !
   1 plan PLAN-SERIAL +! plan PLAN-SERIAL @ plan PLAN-FRAME !
   plan EDGE-SELECT query NULL-PTR NULL-PTR PUSH-LEVEL
   plan query NEW-SOLUTION-READS plan PLAN-SOLUTION-READS !
   plan query plan query SOLUTIONS outer NULL-PTR plan query NAMES false
      SELECTED drop {: t:^ cols:^ :}
   plan query SLICED? if plan t cols SLICE-TABLE else t then {: table:^ :}
   plan POP-LEVEL  whole plan PLAN-WHOLE !
   outer plan PLAN-FRAME ! scope plan PLAN-SCOPE !
   out plan PLAN-OUT ! as plan PLAN-AGGREGATES !
   reads plan PLAN-SOLUTION-READS !
   plan items query plan table cols SUBSTITUTED cols false CHILD-ITEM ;

\ The query's text, which the statement writes after the plan's CTEs.
: STATEMENT ( ^plan -- ^rel )
   {: plan :}
   plan TREE {: state :}
   state SYNTAX-ROOT @ {: query:n :}
   state query NODE-K {: kind:n :}
   query plan PLAN-NODE !
   plan EDGE-SELECT query NULL-PTR NULL-PTR PUSH-LEVEL
   \ A fixed read, counted first: a rejection points at what to cut.
   kind N-SELECT = if plan +READ then
   plan query NEW-SOLUTION-READS plan PLAN-SOLUTION-READS !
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

\ Writes each rows read's columns into its list.
: FILL-READ-LISTS ( ^plan -- )
   PLAN-ROWS-READS @ begin MATCH nullable
      none OF exit ENDOF
      some OF {: r:^ :}
         r ROWS-READ-LIST @ r ROWS-READ-FIRST @ FILL-READ-LIST
         r ROWS-READ-NEXT @
      ENDOF
   ;MATCH again ;

\ 1 + K of the alias `tK` a text starts with, 0 where none starts it.
: ALIAS-HEAD ( str -- n ) ALIAS-PREFIX drop 1+ ;

\ The place in cs of the latest CTE named id, else -1. heads holds 1 + the
\ latest place per ALIAS-HEAD, older 1 + the prior place of its head, or 0.
: NAMED-PLACE ( str ^VEC:vector<u32> ^VEC:vector<u32> ^VEC:vector<^cte>
   -- n )
   {: id:str heads:^ older:^ cs:^ :}
   id ALIAS-HEAD {: h:n :}
   h heads VEC:COUNT < 0= if -1 exit then
   heads h VEC:AT @
   begin dup 0<> while
      1- {: at:n :}
      cs at VEC:AT @ CTE-NAME @ id STR:= if at exit then
      older at VEC:AT @
   repeat drop -1 ;

\ Whether the text's plain-state tokens from the first offset to the second end
\ in a `.` then any spaces or comments.
: AFTER-DOT? ( str n n -- bool )
   {: t:str from:n at:n :}
   false from begin dup at < while
      {: dot:bool p:n :} t p PAST-SQL-TOKEN {: e:n :}
      t p e dot DOT-PAST e
   repeat drop ;

\ Marks read each CTE through place last in cs the text names by an unqualified
\ identifier, and in map each `$k` it reads at place k-1, k at most its count.
: MARK-READS ( str ^VEC:vector<u32> ^VEC:vector<u32> ^VEC:vector<^cte> n
   ^VEC:vector<u16> -- )
   {: text:str heads:^ older:^ cs:^ last:n map:^ :}
   0 begin
      dup {: from:n :}
      text swap last 0< if NEXT-REFERENCE else NEXT-READ then
      dup text STR:LEN < while
      {: p:n :}
      text p BYTE-AT [char] $ = if
         text p REFERENCE {: k:n e:n :}
         1 map k 1- VEC:AT !  e
      else
         text p TOKEN-LEN {: len:n :}
         text p len STR:SLICE heads older cs NAMED-PLACE {: place:n :}
         place 0 >= place last <= and if
            text from p AFTER-DOT? 0= if true cs place VEC:AT @ CTE-READ ! then
         then
         p len +
      then
   repeat drop ;

\ Writes t to sql at the offset and keeps it, then each read CTE's body after
\ it, last to first, cut off once marked: answers the CTEs read and listed.
: READ-STATEMENT ( ^plan ^sink ^VEC:vector<u8> n ^rel ^ctes
   ^VEC:vector<u16> -- n n )
   {: plan out:^ sql:^ at:n t:^ list:^ map:^ :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   0 0 list CTES-FIRST @ begin
      MATCH nullable
         none OF NULLABLE:NONE false ENDOF
         some OF {: k:n h:n c:^ :} false c CTE-READ !
            k 1+  h c CTE-NAME @ ALIAS-HEAD max  c CTE-NEXT @ true
         ENDOF
      ;MATCH
   while repeat drop {: n:n top:n :}
   plan WORK-AL n [type] ^cte VEC:NEW {: cs:^ :}
   plan WORK-AL top 1+ [type] u32 VEC:NEW {: heads:^ :}
   plan WORK-AL n [type] u32 VEC:NEW {: older:^ :}
   0 list CTES-FIRST @ begin
      MATCH nullable
         none OF NULLABLE:NONE false ENDOF
         some OF {: k:n c:^ :} c cs k VEC:AT !
            heads c CTE-NAME @ ALIAS-HEAD VEC:AT {: head:^ :}
            head @ older k VEC:AT !  k 1+ >U32 head !  k 1+ c CTE-NEXT @ true
         ENDOF
      ;MATCH
   while repeat 2drop
   out t WRITE-REL  sql VEC:COUNT {: end:n :}
   sql VEC:BYTES at STR-SKIP heads older cs n 1- map MARK-READS
   n begin dup 0 > while
      1- {: place:n :} cs place VEC:AT @ {: c:^ :}
      c CTE-READ @ if
         out c CTE-BODY @ WRITE-REL
         sql VEC:BYTES end STR-SKIP heads older cs place map MARK-READS
         sql end VEC:RESIZE
      then
      place
   repeat drop
   0 n 0 ?do cs i VEC:AT @ CTE-READ @ if 1+ then loop  n
   work mark ARENA:CUT ;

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
      node CALL-NODE = if UNKNOWN-OID else TEXT-OID then
   then
   params PARAMETER+ ;

\ Appends the statement with only the CTEs it reads, counted first so the
\ arena holds no copy; pushes to params each parameter it reads, $1 first.
: EMIT ( ^syntax ^store ^VEC:vector<^VEC:vector<member>> ^VEC:vector<u8>
   ^VEC:vector<PG:parameter> -- )
   {: state store:^ members:^ sql:^ params :}
   state SYNTAX-ARENA @ ARENA:ALLOCATOR {: al:^ :}
   al [type] plan ALLOC:NEW {: plan:^ :}
   state SYNTAX-NODES @ SEG-COUNT {: nodes:n :}
   al nodes [type] u16 VEC:NEW plan PLAN-NUMBERS !
   al nodes [type] u16 VEC:NEW plan PLAN-KEPT-PLACES !
   al 0 [type] u32 VEC:NEW plan PLAN-KEPT !
   al 0 [type] nullable<VEC:vector<u32>> VEC:NEW plan PLAN-PLACES !
   al 16 [type] u32 VEC:NEW plan PLAN-HEADS-OF-FITS !
   al 0 [type] fit VEC:NEW plan PLAN-FITS !
   al 0 [type] u32 VEC:NEW plan PLAN-FIT-RECORDS !
   state plan PLAN-SYNTAX ! store plan PLAN-STORE ! al plan PLAN-AL !
   members plan PLAN-MEMBERS !
   store STORE-LIMIT @ state BUILDING-CALLS CALL-SHARE
      plan PLAN-SHARE !
   al plan PLAN-SPARE REUSING-ALLOCATOR {: lasting:^ :}
   lasting NEW-CTES plan PLAN-CTES ! lasting NEW-TEXTS plan PLAN-TEXTS !
   plan TEXTS plan PLAN-STATEMENT ! plan TEXTS plan PLAN-LEAVES !
   plan NEW-SQL plan PLAN-EMPTY !
   al [type] binding ALLOC:NEW plan PLAN-COLUMN !
   state SYNTAX-ARENA @ NEW-WRITER plan PLAN-WRITER !
   al SEG-NEW plan PLAN-ARGUMENTS !
   al SEG-NEW plan PLAN-TEXTED !
   al state NEW-VARIABLES plan PLAN-VARIABLES !
   al state NEW-HEADS plan PLAN-HEADS !
   NULLABLE:NONE plan PLAN-OUTER ! s" " plan PLAN-ROW !
   NULL-PTR plan PLAN-REGION !
   NULL-PTR plan PLAN-UNIONS ! NULL-PTR plan PLAN-LEAF-REGION !
   al 0 [type] aggregate VEC:NEW plan PLAN-AGGREGATES !
   al 0 [type] u8 VEC:NEW plan PLAN-KEY-NAME !
   al 0 [type] u8 VEC:NEW plan PLAN-KNOWN-TEXT !
   plan PLAN-STRINGS {: strings:^ :}
   strings state SYNTAX-ARENA @ 16 MAP:HASH-KEY INTERNS-INIT
   NULLABLE:NONE plan PLAN-ROWS-READS !
   al store STORE-CALLS @ VEC:COUNT [type] call-read VEC:NEW plan PLAN-CALLS !
   al store STORE-HEADS @ VEC:COUNT [type] str VEC:NEW plan PLAN-HEAD-NAMES !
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
   al 0 [type] bool VEC:NEW plan PLAN-BOUND !
   INDEXES plan PLAN-FRESH !
   al NEW-CURSORS plan PLAN-CURSORS !
   al 0 [type] level VEC:NEW plan PLAN-LEVELS !  -1 plan PLAN-WHOLE !
   NULL-PTR plan PLAN-LOWER !
   NULL-PTR plan PLAN-COLLECTED !
   NULLABLE:NONE plan PLAN-GRAPHS !
   plan STATEMENT {: t:^ :}
   plan FILL-READ-LISTS
   plan PLAN-CTES @ {: ctes:^ :}  ctes CTES-FIRST @ {: first :}
   plan first t WITH-REL {: r:^ :}
   al NULLABLE:NONE NEW-SINK {: count:^ :}
   count r WRITE-REL
   sql VEC:COUNT {: at:n :}
   sql  at count SINK-COUNT @ +  VEC:RESERVE
   al sql NULLABLE:SOME NEW-SINK {: out:^ :}
   \ With no CTE read, t is the statement; with all, r; else r less the unread.
   al plan PLAN-ARGUMENTS @ SEG-COUNT [type] u16 VEC:NEW {: map:^ :}
   plan out sql at t ctes map READ-STATEMENT {: read:n all:n :}
   read 0<> if
      sql at VEC:RESIZE
      read all = if r else plan first t WITH-REL then  out swap WRITE-REL
   then
   sql at map NUMBER-READ
   map VEC:COUNT 0 ?do
      map i VEC:AT @ 0<> if plan i 1+ params SEND-PARAMETER then
   loop ;

: INSTALL-EMIT ( -- )
   ['] GROUP is GROUP-SQL ['] SELECT-ITEM is SUBQUERY-ITEM ;

INSTALL-EMIT

\ Emits a fork of the query on the store and the members the keys text
\ lists, read with the scratch cut back to its mark before the emit.
: COMPILE-FORK ( ^syntax ^store str ^VEC:vector<u8>
      ^VEC:vector<PG:parameter> n -- )
   {: state:^ store:^ keys:str sql:^ params scratch:n :}
   state SYNTAX-WORK @ {: work:^ :}
   state SYNTAX-FORK {: fork:^ :}
   keys store state SYNTAX-ARENA @ work READ-MEMBERS {: members:^ :}
   work scratch ARENA:CUT
   fork store members sql params EMIT ;

\ Compiles in frames of the query's arena and of its scratch, both cut on
\ return, so the parse's bytes and position stay as they were.
: COMPILE-IN ( ^syntax ^store str ^VEC:vector<u8> ^VEC:vector<PG:parameter>
      -- )
   {: state:^ store:^ keys:str sql:^ params :}
   state SYNTAX-ARENA @ {: arena:^ :}
   state SYNTAX-WORK @ {: work:^ :}
   arena ARENA:MARK {: at:n :}
   work ARENA:MARK {: scratch:n :}
   [: state store keys sql params scratch COMPILE-FORK ;]
   [: work scratch ARENA:CUT  arena at ARENA:CUT ;] finally ;

;package
