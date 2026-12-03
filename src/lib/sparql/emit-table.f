\ Relations as FROM items: columns, select lists, presented columns, the
\ UNION ALL text, subselects, aliases and adoption.
\
\ A union's column is native where every branch binding it has a shape of
\ one root, the root's where they differ, NULL where a branch does not bind
\ it. A native one has the digest every branch binding it has, so
\ PostgreSQL can push a constant's compare through the digest into each
\ branch.
\
\ [NOT] EXISTS substitutes the solution it reads (SPARQL 1.1 section
\ 18.6): each binding of a variable that solution binds meets its binding
\ once, where it is made: a slot, GRAPH's variable, BIND's, a VALUES or
\ subquery column, a walk's end. A variable it binds always is bound only
\ within a run of joins, whose slots also meet each other there. A FILTER's
\ and a BIND's expression read their scope through the substitution, and a
\ nested EXISTS substitutes that scope, the innermost solution first.

require src/lib/sparql/store.f
require src/lib/vector.f
require src/lib/sparql/statement.f
require src/lib/sparql/write.f
require src/lib/sparql/emit-plan.f
require src/lib/sparql/emit-binding.f
require src/lib/sparql/emit-candidate.f
require src/lib/sparql/emit-triple.f

package SPARQL
private

\ The bytes a column of the binding copies: its value and the copies
\ behind it.
: COPIED ( ^binding -- n ) BINDING-SQL @ dup SQL-LEN swap COPIES + ;

\ Folds branch b, the first where first holds, into the union's columns:
\ one per variable some branch binds, always only where every branch's is.
: +BRANCH-COLUMNS ( ^plan ^VEC:vector<binding> bool ^relation -- )
   {: plan cols:^ first:bool b:^ :}
   b RELATION-BINDINGS @ {: bs:^ :}
   cols VEC:COUNT 0 ?do
      cols i VEC:AT {: c:^ :}
      bs c BINDING-VAR @ FIND-VAR {: k:n :}
      k 0< if false c BINDING-ALWAYS !
      else
         bs k VEC:AT {: y:^ :}
         y BINDING-ALWAYS @ 0= if false c BINDING-ALWAYS ! then
         c BINDING-SHAPE @ {: form:n :} y BINDING-SHAPE @ {: t:n :}
         form GENERIC <> if
            plan form t ONE-ROOT? if plan form t UNITED else GENERIC then
            c BINDING-SHAPE !
         then
         c BINDING-SHAPE @ GENERIC =
         c BINDING-DIGEST @ y BINDING-DIGEST @ STR:= 0= or
         if s" " c BINDING-DIGEST ! then
         c BINDING-SQL @ {: v:^ :} v REL-COPIES @ y COPIED max v REL-COPIES !
      then
   loop
   bs VEC:COUNT 0 ?do
      bs i VEC:AT {: y:^ :}
      cols y BINDING-VAR @ FIND-VAR 0< if
         y BINDING-SHAPE @ {: t:n :} t 0< if GENERIC else t then {: form:n :}
         cols y BINDING-VAR @ form plan NEW-SQL s" " BIND
         first y BINDING-ALWAYS @ and cols LAST BINDING-ALWAYS !
         y BINDING-DIGEST @ cols LAST BINDING-DIGEST !
         y COPIED cols LAST BINDING-SQL @ REL-COPIES !
      then
   loop ;

\ The cells of a set of one bit per store shape.
: BIT-CELLS ( ^plan -- n ) PLAN-STORE @ STORE-SHAPES @ VEC:COUNT 64 / 1+ ;

\ A set of one bit per store shape, all clear.
: NEW-BITS ( ^plan ^ALLOC:allocator -- ^n )
   {: plan al:^ :}
   al plan BIT-CELLS cells ALLOC:BYTES drop CELL-VIEW ;

\ Bit k of the set: its cell and its mask.
: BIT-OF ( ^n n -- ^n n )
   {: bits:^ k:n :} bits k 64 / cells + 1 k 64 mod lshift ;

: BIT-SET? ( ^n n -- bool ) BIT-OF swap @ and 0<> ;

: +BIT ( ^n n -- ) BIT-OF over @ or swap ! ;

\ The list's record of var, added with no root set when missing.
: PROBE-OF ( ^plan ^VEC:vector<probe> n -- ^probe )
   {: plan xs:^ var:n :}
   xs VEC:COUNT 0 ?do
      xs i VEC:AT {: x:^ :}
      x PROBE-VAR @ var = if x unloop exit then
   loop
   xs VEC:PUSH {: x:^ :} var x PROBE-VAR !
   plan plan AL NEW-BITS x PROBE-ROOTS ! x ;

: +PROBES ( ^plan ^item ^relation -- )
   {: plan it:^ b:^ :}
   b RELATION-BINDINGS @ {: bs:^ :}
   it ITEM-COLUMNS @ {: cols:^ :}
   it ITEM-PROBES @ {: xs:^ :}
   cols VEC:COUNT 0 ?do
      cols i VEC:AT BINDING-VAR @ {: var:n :}
      bs var FIND-VAR {: k:n :}
      k -1 > if
         bs k VEC:AT BINDING-SHAPE @ {: t:n :}
         t 0< 0= if
            plan xs var PROBE-OF PROBE-ROOTS @ plan t ROOT +BIT
         then
      then
   loop ;

\ The union's columns, of the allocator.
: COLUMNS-IN ( ^plan ^ALLOC:allocator ^VEC:vector<relation>
      -- ^VEC:vector<binding> )
   {: plan al:^ branches:^ :}
   al 0 BINDINGS-IN {: cols:^ :}
   branches VEC:COUNT 0 ?do
      plan cols i 0= branches i VEC:AT +BRANCH-COLUMNS
   loop cols ;

: COLUMNS ( ^plan ^VEC:vector<relation> -- ^VEC:vector<binding> )
   {: plan branches:^ :} plan plan AL branches COLUMNS-IN ;

\ Leaves r the bindings of the listed variables it binds always.
: KEEP-READ ( ^plan ^VEC:vector<n> ^relation -- )
   {: plan vars:^ r:^ :}
   r RELATION-BINDINGS @ {: bs:^ :}
   plan 0 NEW-BINDINGS {: cols:^ :}
   vars LEN 0 ?do
      bs vars i VEC:AT @ FIND-VAR {: k:n :}
      k -1 > if
         bs k VEC:AT {: b:^ :}
         b BINDING-ALWAYS @ if b cols COPY-BINDING then
      then
   loop cols r RELATION-BINDINGS ! ;

\ s takes every field of o.
: MOVE-BINDING ( ^binding ^binding -- )
   {: s:^ o:^ :}
   o BINDING-VAR @ s BINDING-VAR ! s o TAKE
   o BINDING-ALWAYS @ s BINDING-ALWAYS ! ;

\ r drops its binding of the variable; the later bindings move down.
: FORGET ( ^relation n -- )
   {: r:^ var:n :}
   r RELATION-BINDINGS @ {: bs:^ :}
   bs var FIND-VAR {: k:n :}
   bs VEC:COUNT 1- k ?do bs i VEC:AT bs i 1+ VEC:AT MOVE-BINDING loop
   bs bs VEC:COUNT 1- VEC:RESIZE ;

\ The fresh variables a path made that the scope and occs bind: occs is the
\ second of the two items that mention each, so nothing reads them later.
: SETTLED ( ^plan ^VEC:vector<binding> ^VEC:vector<binding>
      -- ^VEC:vector<n> )
   {: plan scope:^ occs:^ :}
   plan PLAN-FRESH @ {: fresh:^ :}
   INDEXES occs VEC:COUNT 0 ?do
      occs i VEC:AT BINDING-VAR @ {: var:n :}
      fresh var INDEXED? if
         scope var FIND-VAR -1 > if plan swap var +INDEX then
      then
   loop ;

: FORGET-ALL ( ^relation ^VEC:vector<n> -- )
   {: r:^ vars:^ :}
   vars LEN 0 ?do r vars i VEC:AT @ FORGET loop ;

\ Forgets r's bindings of variables SUBSTITUTED?, once their slots have met.
: UNSUBSTITUTE ( ^plan ^relation -- )
   {: plan r:^ :}
   plan WORK-ARENA {: work:^ :}
   work ARENA:MARK {: mark:n :}
   r RELATION-BINDINGS @ {: bs:^ :}
   INDEXES bs LEN 0 ?do
      bs i VEC:AT BINDING-VAR @ {: var:n :}
      plan var SUBSTITUTED? if plan swap var +WORK-INDEX then
   loop {: vars:^ :}
   r vars FORGET-ALL
   work mark ARENA:CUT ;

\ Appends ` FROM ` with r's FROM as it is now, since it may grow.
: +FROM-OF ( ^rel ^relation -- )
   {: out:^ r:^ :}
   r RELATION-FROM @ {: from:^ :}
   from EMPTY? 0= if out s"  FROM " +TEXT out from +VIEW then ;

\ Appends ` FROM ` and ` WHERE ` with r's FROM and WHERE as they are
\ now, since either may grow.
: +FROM-WHERE ( ^plan ^rel ^relation -- )
   {: plan out:^ r:^ :}
   out r +FROM-OF plan out r RELATION-WHERE @ +WHERE ;

\ Appends the binding's value in form shape: native as it is, else a term.
: +VALUE ( ^plan ^rel ^binding n -- )
   {: plan v:^ b:^ shape:n :}
   shape 0< if plan v b +TERM else v b +BINDING then ;

\ Appends ` x AS vK`, the binding as a column of form shape.
: +COLUMN ( ^plan ^rel ^binding n -- )
   {: plan v:^ b:^ shape:n :}
   v s"  " +SQL plan v b shape +VALUE
   v s"  AS " +SQL v b BINDING-VAR @ +NAME ;

\ Appends NULL typed as form shape.
: +NULL ( ^plan ^rel n -- )
   {: plan v:^ shape:n :}
   shape 0< if v s" NULL::jsonb" +SQL
   else v plan shape SHAPE@ SHAPE-IN @ s" NULL::jsonb" +CALL then ;

\ Appends `SELECT columns`, the relation's bindings.
: +SELECT-LIST ( ^plan ^rel ^relation -- )
   {: plan out:^ r:^ :}
   r RELATION-BINDINGS @ {: bs:^ :}
   out s" SELECT" +SQL
   bs VEC:COUNT 0 ?do
      i 0<> if out s" ," +SQL then
      bs i VEC:AT {: b:^ :}
      plan out b b BINDING-SHAPE @ +COLUMN
   loop ;

\ Appends `SELECT columns FROM ... WHERE ...`, the relation's solutions.
: +SELECT ( ^plan ^rel ^relation -- )
   {: plan out:^ r:^ :}
   plan out r +SELECT-LIST plan out r +FROM-WHERE ;

\ The same with x, their row number, as a last column rn. No variable's
\ column takes the name rn.
: +NUMBERED ( ^plan ^rel ^relation str -- )
   {: plan out:^ r:^ x:str :}
   plan out r +SELECT-LIST
   r RELATION-BINDINGS @ VEC:COUNT 0<> if out s" ," +SQL then
   out s"  " +SQL out x +SQL out s"  AS rn" +SQL
   plan out r +FROM-WHERE ;

\ Binds var to what the union's column of form shape holds in branch b:
\ b's value in that form, NULL where b binds none, a rel of ts.
: +PRESENTED ( ^plan ^texts ^VEC:vector<binding> ^relation n n -- )
   {: plan ts:^ list:^ b:^ var:n shape:n :}
   b RELATION-BINDINGS @ {: bs:^ :}
   bs var FIND-VAR {: k:n :}
   ts NEW-REL {: v:^ :}
   k 0< if plan v shape +NULL else plan v bs k VEC:AT shape +VALUE then
   list var shape v s" " BIND
   k 0< if false list LAST BINDING-ALWAYS ! exit then
   bs k VEC:AT BINDING-ALWAYS @ list LAST BINDING-ALWAYS ! ;

\ Branch b as the union of columns cols presents it, u and its values
\ in the work arena: the values are of transient texts.
: PRESENTED ( ^plan ^relation ^VEC:vector<binding> -- ^relation )
   {: plan b:^ cols:^ :}
   plan WORK-AL {: al:^ :}
   al NEW-TEXTS {: ts:^ :} LIFETIME-SCRATCH ts TEXTS-LIFETIME !
   al [type] relation ALLOC:NEW {: u:^ :}
   b RELATION-FROM @ b RELATION-WHERE @ al cols VEC:COUNT BINDINGS-IN
   u INIT-RELATION b RELATION-JOINED @ u RELATION-JOINED !
   cols VEC:COUNT 0 ?do
      cols i VEC:AT {: c:^ :}
      plan ts u RELATION-BINDINGS @ b c BINDING-VAR @
         c BINDING-SHAPE @ +PRESENTED
   loop u ;

\ A NULL chain: a rel of columns, each a text that may take several
\ pieces, and the last piece of each.
STRUCTURE chain DERIVE addr
   FIELD rel ^rel
   FIELD ends ^VEC:vector<^piece>
;STRUCTURE

\ The NULL chain of presented columns cs, of out's texts: column k as a
\ branch binding none of it writes it, `, NULL AS vK`.
: NULL-CHAIN ( ^plan ^rel ^VEC:vector<binding> -- ^chain )
   {: plan out:^ cs:^ :}
   out REL-TEXTS @ {: ts:^ :} ts TEXTS-AL @ {: al:^ :}
   ts NEW-REL {: ch:^ :}
   al cs VEC:COUNT [type] ^piece VEC:NEW {: ends:^ :}
   cs VEC:COUNT 0 ?do
      i 0<> if ch s" ," +SQL then
      cs i VEC:AT {: c:^ :}
      ch s"  " +SQL plan ch c BINDING-SHAPE @ +NULL
      ch s"  AS " +SQL ch c BINDING-VAR @ +NAME ch NULL-PTR END-OPEN
      ch REL-LAST @ ends i VEC:AT !
   loop
   al [type] chain ALLOC:NEW {: chain:^ :}
   ch chain CHAIN-REL ! ends chain CHAIN-ENDS ! chain ;

\ Appends `, x AS vK`, presented column k, with no comma before column 0.
: +COLUMN-AT ( ^plan ^rel ^VEC:vector<binding> n -- )
   {: plan out:^ cs:^ k:n :}
   k 0<> if out s" ," +SQL then
   cs k VEC:AT {: c:^ :} plan out c c BINDING-SHAPE @ +COLUMN ;

: COLUMN-LAST ( ^chain n -- ^piece )
   {: c:^ k:n :} c CHAIN-ENDS @ k VEC:AT @ ;

: COLUMN-FIRST ( ^chain n -- ^piece )
   {: c:^ k:n :}
   k 0= if c CHAIN-REL @ REL-FIRST @ exit then
   c k 1- COLUMN-LAST PIECE-NEXT @ ;

\ The bytes of the chain's columns k up to j.
: RUN-BYTES ( ^chain n n -- n )
   {: c:^ k:n j:n :}
   c j 1- COLUMN-LAST {: last:^ :}
   0 c k COLUMN-FIRST begin dup last <> while
      {: m:n p:^ :} m p PIECE-TEXT @ STR:LEN + p PIECE-NEXT @
   repeat PIECE-TEXT @ STR:LEN + ;

\ The first of the columns cs from k on that bindings bs bind, else
\ their count.
: RUN-END ( ^VEC:vector<binding> ^VEC:vector<binding> n -- n )
   {: bs:^ cs:^ k:n :}
   cs VEC:COUNT k ?do
      bs cs i VEC:AT BINDING-VAR @ FIND-VAR -1 > if i unloop exit then
   loop cs VEC:COUNT ;

\ Appends presented columns k up to j, none of which the branch binds: a
\ view of their NULL chain pieces if longer than its rel and piece.
: +RUN ( ^plan ^rel ^VEC:vector<binding> ^chain n n -- )
   {: plan out:^ cs:^ ch:^ k:n j:n :}
   ch k j RUN-BYTES [type] rel width>n [type] piece width>n + > if
      out ch CHAIN-REL @ ch k COLUMN-FIRST ch j 1- COLUMN-LAST 0 +SPAN exit
   then
   j k ?do plan out cs i +COLUMN-AT loop ;

\ Appends the columns of u, branch b presented, from k on, and answers
\ the NULL chain: ch, else made on the first column b binds none of.
: +PRESENTED-LIST ( ^plan ^rel ^relation ^relation n ^chain
      -- ^chain )
   {: plan out:^ b:^ u:^ from:n ch:^ :}
   b RELATION-BINDINGS @ {: bs:^ :}
   u RELATION-BINDINGS @ {: cs:^ :}
   ch from begin dup cs VEC:COUNT < while
      {: c:^ k:n :}
      bs cs k RUN-END {: j:n :}
      j k = if plan out cs k +COLUMN-AT c k 1+
      else
         c NULL-PTR = if plan out cs NULL-CHAIN else c then {: nc:^ :}
         plan out cs nc k j +RUN nc j
      then
   repeat drop ;

\ Appends what follows a branch's cols columns: x as rn unless empty, then
\ u's FROM and WHERE, the WHERE as ok where ok holds.
: +TAIL ( ^plan ^rel ^relation n str bool -- )
   {: plan out:^ u:^ cols:n x:str ok:bool :}
   x STR:LEN 0<> if
      cols 0<> if out s" ," +SQL then
      out s"  " +SQL out x +SQL out s"  AS rn" +SQL
   then
   ok if
      cols 0<> x STR:LEN 0<> or if out s" ," +SQL then
      out s"  (" +SQL plan out u RELATION-WHERE @ +CLAUSE
      out s" ) AS ok" +SQL out u +FROM-OF
   else plan out u +FROM-WHERE then ;

\ Appends `SELECT <cols> FROM ... WHERE ...` of r as cols presents it, x as
\ rn unless empty, the WHERE as ok where ok holds; answers the NULL chain.
: +BRANCH ( ^plan ^rel ^relation ^VEC:vector<binding> str bool ^chain
      -- ^chain )
   {: plan out:^ r:^ cols:^ x:str ok:bool ch:^ :}
   plan WORK-ARENA {: work:^ :}
   work ARENA:MARK {: mark:n :}
   plan r cols PRESENTED {: u:^ :}
   out s" SELECT" +SQL
   plan out r u 0 ch +PRESENTED-LIST {: nc:^ :}
   plan out u cols VEC:COUNT x ok +TAIL
   work mark ARENA:CUT nc ;

\ Appends `SELECT alias.*, <cols> FROM ... WHERE ...`: the CTE's columns,
\ then arm a's as cols presents them; answers the NULL chain.
: +ARM ( ^plan ^rel ^relation str ^VEC:vector<binding> ^chain
      -- ^chain )
   {: plan out:^ a:^ alias:str cols:^ ch:^ :}
   plan WORK-ARENA {: work:^ :}
   work ARENA:MARK {: mark:n :}
   plan a cols PRESENTED {: u:^ :}
   u RELATION-BINDINGS @ {: bs:^ :}
   out s" SELECT " +SQL out alias +SQL out s" .*" +SQL
   bs VEC:COUNT 0<> if
      out s" ," +SQL
      bs 0 VEC:AT {: b:^ :} plan out b b BINDING-SHAPE @ +COLUMN
   then
   plan out a u 1 ch +PRESENTED-LIST {: nc:^ :}
   plan out u +FROM-WHERE
   work mark ARENA:CUT nc ;

\ Appends clause ok as one condition, `true` for none.
: +OK ( ^plan ^rel ^clause -- )
   {: plan out:^ ok:^ :}
   out SQL-LEN {: len:n :} plan out ok +CLAUSE
   out SQL-LEN len = if out s" true" +SQL then ;

\ Appends each binding's value, a comma between two.
: +VALUE-LIST ( ^plan ^rel ^VEC:vector<binding> -- )
   {: plan out:^ vs:^ :}
   vs VEC:COUNT 0 ?do
      i 0<> if out s" , " +SQL then
      vs i VEC:AT {: v:^ :} plan out v v BINDING-SHAPE @ +VALUE
   loop ;

\ Appends `, <value>` for each binding.
: +VALUES-OF ( ^plan ^rel ^VEC:vector<binding> -- )
   {: plan out:^ vs:^ :}
   vs VEC:COUNT 0<> if out s" , " +SQL then plan out vs +VALUE-LIST ;

\ Appends `(<ok's +OK>, <cols as the union presents m>)`, with no ok
\ where ok is NULL-PTR.
: +VALUES-ROW ( ^plan ^rel ^clause ^relation ^VEC:vector<binding> -- )
   {: plan out:^ ok:^ m:^ cols:^ :}
   out s" (" +SQL ok NULL-PTR <> if plan out ok +OK then
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan m cols PRESENTED RELATION-BINDINGS @ {: vs:^ :}
   ok NULL-PTR = if plan out vs +VALUE-LIST else plan out vs +VALUES-OF then
   work mark ARENA:CUT out s" )" +SQL ;

\ Appends ` AS x(ok, <cols' names>)`, with no ok where ok is false.
: +VALUES-NAMES ( ^rel str ^VEC:vector<binding> bool -- )
   {: out:^ x:str cols:^ ok:bool :}
   out s"  AS " +TEXT out x +TEXT out s" (" +SQL
   ok if out s" ok" +SQL then
   cols VEC:COUNT 0 ?do
      i 0<> ok or if out s" , " +SQL then
      out cols i VEC:AT BINDING-VAR @ +NAME
   loop out s" )" +SQL ;

\ Appends the branches as the union of columns cols presents them, each
\ WHERE a column ok where ok holds.
: +UNION-ALL ( ^plan ^rel ^VEC:vector<relation> ^VEC:vector<binding> bool
      -- )
   {: plan out:^ branches:^ cols:^ ok:bool :}
   NULL-PTR branches VEC:COUNT 0 ?do
      {: ch:^ :}
      i 0<> if out s"  UNION ALL " +TEXT then
      plan out branches i VEC:AT cols s" " ok ch +BRANCH
   loop drop ;

\ Appends the branches as one UNION ALL derived table of columns cols, as
\ +UNION-ALL writes them.
: +UNION-TEXT ( ^plan ^rel ^VEC:vector<relation> ^VEC:vector<binding>
      bool -- )
   {: plan out:^ branches:^ cols:^ ok:bool :}
   out s" (" +TEXT plan out branches cols ok +UNION-ALL out s" )" +TEXT ;

\ The branches as one UNION ALL derived table, as +UNION-ALL writes them,
\ and its columns.
: UNION-TABLE ( ^plan ^VEC:vector<relation> bool
      -- ^rel ^VEC:vector<binding> )
   {: plan branches:^ ok:bool :}
   plan branches COLUMNS {: cols:^ :}
   plan NEW-SQL {: out:^ :}
   plan out branches cols ok +UNION-TEXT out cols ;

\ The relation as a derived table, and its columns.
: SUBSELECT ( ^plan ^relation -- ^rel ^VEC:vector<binding> )
   {: plan r:^ :}
   plan NEW-SQL {: out:^ :}
   out s" (" +TEXT plan out r +SELECT out s" )" +TEXT
   out r RELATION-BINDINGS @ ;

\ Appends derived table t under the alias to from.
: +AS-OF ( ^rel ^rel str -- )
   {: t:^ from:^ alias:str :}
   from t +REL from s"  AS " +TEXT from alias +TEXT ;

\ Appends the derived table under a new alias to from; answers the alias.
: +AS ( ^plan ^rel ^rel -- str )
   {: plan t:^ from:^ :}
   plan NEXT-ALIAS {: alias:str :} t from alias +AS-OF alias ;

\ b binds column c of the derived table under alias, each leaf's copies
\ what c copies; b may be c.
: SET-COLUMN ( ^plan ^binding str ^binding -- )
   {: plan b:^ alias:str c:^ :}
   c BINDING-VAR @ {: var:n :}
   c BINDING-ALWAYS @ {: always:bool :} c COPIED {: copied:n :}
   c BINDING-DATA @ {: data:^ :} c BINDING-ALIAS @ {: was:str :}
   var b BINDING-VAR ! always b BINDING-ALWAYS ! b c TAKE
   plan alias var COLUMN-OF b true SET-SQL
   \ Only the first table c is read under selects c's key columns.
   data NULL-PTR <> was STR:LEN 0= and if
      data b BINDING-DATA ! alias b BINDING-ALIAS !
   then
   copied b BINDING-SQL @ REL-COPIES ! ;

\ Each binding of cols becomes, in place, its column of the derived table
\ under alias.
: RELABEL ( ^plan str ^VEC:vector<binding> -- )
   {: plan alias:str cols:^ :}
   cols VEC:COUNT 0 ?do
      cols i VEC:AT {: c:^ :} plan c alias c SET-COLUMN
   loop ;

\ The columns cols of a derived table under alias as bindings there, of
\ the allocator, with room for n bindings beyond them.
: ALIASED-IN ( ^plan ^ALLOC:allocator str ^VEC:vector<binding> n
      -- ^VEC:vector<binding> )
   {: plan al:^ alias:str cols:^ k:n :}
   al cols VEC:COUNT k + BINDINGS-IN {: occs:^ :}
   cols VEC:COUNT 0 ?do
      plan occs VEC:PUSH alias cols i VEC:AT SET-COLUMN
   loop occs ;

: ALIASED ( ^plan str ^VEC:vector<binding> -- ^VEC:vector<binding> )
   {: plan alias:str cols:^ :} plan plan AL alias cols 0 ALIASED-IN ;

\ Closes from's lateral VALUES as x([ok,] <cols>) and answers the work
\ arena's joined relation over from and where, gaining x.ok where ok holds.
: VALUES-RELATION ( ^plan ^rel ^clause ^VEC:vector<binding> bool
      -- ^relation )
   {: plan from:^ where:^ cols:^ ok:bool :}
   from s" )" +SQL
   plan NEXT-ALIAS {: x:str :} from x cols ok +VALUES-NAMES
   ok if
      plan NEW-SQL {: a:^ :} a x +SQL a s" .ok" +SQL plan where a +NAMED
   then
   plan WORK-AL from where plan plan WORK-AL x cols 0 ALIASED-IN
   RELATION-IN {: r:^ :} true r RELATION-JOINED ! r ;

\ Appends the derived table under a new alias to from and answers its
\ columns as bindings there, and the alias.
: +TABLE-ALIAS ( ^plan ^rel ^VEC:vector<binding> ^rel
      -- ^VEC:vector<binding> str )
   {: plan t:^ cols:^ from:^ :}
   plan t from +AS {: alias:str :}
   plan alias cols ALIASED alias ;

: +TABLE ( ^plan ^rel ^VEC:vector<binding> ^rel
      -- ^VEC:vector<binding> )
   +TABLE-ALIAS drop ;

\ b's variable may be missing on a row.
: MAY-MISS ( ^binding -- ) false swap BINDING-ALWAYS ! ;

\ The list drops its bindings of the variables the scope binds; the
\ others keep their order.
: DROP-MET ( ^VEC:vector<binding> ^VEC:vector<binding> -- )
   {: scope:^ list:^ :}
   0 list VEC:COUNT 0 ?do
      list i VEC:AT {: o:^ :}
      scope o BINDING-VAR @ FIND-VAR 0< if
         list over VEC:AT o MOVE-BINDING 1+
      then
   loop list swap VEC:RESIZE ;

\ The list keeps only its bindings of the variables the scope binds, in
\ their order.
: KEEP-MET ( ^VEC:vector<binding> ^VEC:vector<binding> -- )
   {: scope:^ list:^ :}
   0 list VEC:COUNT 0 ?do
      list i VEC:AT {: o:^ :}
      scope o BINDING-VAR @ FIND-VAR -1 > if
         list over VEC:AT o MOVE-BINDING 1+
      then
   loop list swap VEC:RESIZE ;

\ The list's bindings move up behind copies of the scope's.
: SCOPE-FIRST ( ^VEC:vector<binding> ^VEC:vector<binding> -- )
   {: scope:^ list:^ :}
   scope VEC:COUNT {: s:n :} list VEC:COUNT {: m:n :}
   list s m + VEC:RESIZE
   m 0 ?do
      m 1- i - {: k:n :}
      list s k + VEC:AT list k VEC:AT MOVE-BINDING
   loop
   s 0 ?do list i VEC:AT scope i VEC:AT MOVE-BINDING loop ;

\ Meets each binding of the optional list into r's bindings; a list longer
\ than the scope is consumed: r adopts it, the scope's bindings first.
: ADOPT-ALL ( ^plan ^relation ^VEC:vector<binding> ^clause -- )
   {: plan r:^ list:^ where:^ :}
   r RELATION-BINDINGS @ {: scope:^ :}
   list VEC:COUNT scope VEC:COUNT <= if
      plan scope list where true MEET-ALL exit
   then
   list VEC:COUNT 0 ?do
      list i VEC:AT {: o:^ :}
      scope o BINDING-VAR @ FIND-VAR -1 > if
         plan scope o where true MEET
      else o MAY-MISS then
   loop
   scope list DROP-MET scope list SCOPE-FIRST
   list r RELATION-BINDINGS ! ;

\ Appends the OPTIONAL's derived table under a new alias to r's FROM; its
\ columns, rewritten in place, meet r's bindings in on and r may adopt them.
: ADOPT-TABLE ( ^plan ^rel ^VEC:vector<binding> ^relation
      ^clause -- )
   {: plan t:^ cols:^ r:^ on:^ :}
   plan t r RELATION-FROM @ +AS {: alias:str :}
   plan alias cols RELABEL plan r cols on ADOPT-ALL ;

\ Joins the derived table into r under the alias it answers, less what it
\ SETTLED, meeting by the plan's column binding; the item's stay for late folds.
: JOIN-TABLE ( ^plan ^rel ^VEC:vector<binding> ^relation -- str )
   {: plan t:^ cols:^ r:^ :}
   r RELATION-BINDINGS @ {: scope:^ :}
   plan scope cols SETTLED {: done:^ :}
   plan t r RELATION-FROM @ +AS {: alias:str :}
   plan PLAN-COLUMN @ {: b:^ :}
   cols VEC:COUNT 0 ?do
      plan b alias cols i VEC:AT SET-COLUMN
      plan scope b r RELATION-WHERE @ false MEET
   loop r done FORGET-ALL alias ;

\ The derived table's rows whose columns meet the substitution.
: SUBSTITUTED ( ^plan ^rel ^VEC:vector<binding> -- ^rel )
   {: plan t:^ cols:^ :}
   plan PLAN-OUTER @ BINDS-ANY? 0= if t exit then
   plan NEW-SQL {: from:^ :} plan NEW-CLAUSE {: where:^ :}
   plan t cols from +TABLE {: occs:^ :}
   occs VEC:COUNT 0 ?do plan occs i VEC:AT where +OUTER loop
   where CLAUSE-EMPTY? if t exit then
   plan NEW-SQL {: out:^ :}
   out s" (SELECT * FROM " +TEXT out from +REL plan out where +WHERE
   out s" )" +TEXT out ;

;package
