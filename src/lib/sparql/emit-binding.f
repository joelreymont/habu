\ Variables and their bindings: syntax tests, aliases, the relations and
\ bindings made, layers, shapes and the meeting of two bindings.
\
\ Two always bindings of a variable meet as equal,
\ a native one the anchor: native
\ `=` within a shape and between a part and a shape it is within, `col =
\ in(term)` against a term, a keyed column's key `=` or `= ANY` a VALUES
\ column's keys in its set, JSONB `=` between terms. A maybe binding
\ meets also where either is NULL, and the variable is then the first
\ bound of the two, their COALESCE: a merged value. PostgreSQL tests
\ `IS NULL OR` row by row, so a triple's FROM item X, or an OPTIONAL's derived
\ table under its LEFT JOIN (emit-fold.f), that meets maybe bindings
\ k1..kn of the items on its left by e1..en, on its columns an index serves,
\ tests those meetings itself, as `LATERAL (SELECT * FROM X WHERE M AND e1
\ UNION ALL SELECT * FROM X WHERE M AND k1 IS NULL AND (k1 IS NULL OR e1))`, M
\ its meetings with always ones: a row that binds k1 finds X's rows by index.
\ So does a derived table X on each column an index serves that a triple of
\ each branch names, where X is triples without walks, FILTERs, BINDs, groups,
\ UNIONs and GRAPHs, or a sub-SELECT of such projecting the column plain or
\ grouping by it, with no ORDER BY, slice or aggregate but COUNT, no volatile
\ or built value and no EXISTS in a value or CTE of its own, so each read
\ gives the same rows; X is read once per branch, the last through one
\ materialized copy of it, so rows that leave every k unbound read X's rows
\ once per statement. Where those reads would take the reads counted so far
\ past MOST, X joins as it would ungated. An OPTIONAL's copy also holds its
\ FILTERs on what X binds always that call no EXISTS, so such a row reads back
\ only rows they keep; a triple's X, read by index, is read in the last branch
\ through a copy of its own tests and the non-volatile conjuncts of the
\ group's such FILTERs, only where those add a condition to its tests.
\ An OPTIONAL's X whose own column, one an index serves, binds maybe a
\ variable the items on its left bind always gates that meeting so, its k that
\ column: PostgreSQL tests e without a read in a union's branch that leaves k
\ unbound, and the copy holds only X's rows with k NULL, which meet every row
\ on the left.
\ Of n, branch i holds k1..k(i-1) IS NULL, ei and `(kj IS NULL OR ej)` for
\ each later j, and the last each k IS NULL, so a pair of rows is in one
\ branch. The last repeats the meetings, true there, since PostgreSQL
\ estimates that a test of no column of X keeps every row, and a later join
\ would then hash its whole table for each row on X's left. One that a
\ meeting would
\ merge again, or that a group's or an OPTIONAL's FILTERs, a BIND together
\ with what reads it after the BIND, or the projection with ORDER BY's keys
\ read more than once, is first a column,
\ `CROSS JOIN LATERAL (SELECT COALESCE(..) AS vK OFFSET 0)`, so k meetings
\ of a variable write k values, not k squared, and k reads one.
\ An EXISTS whose WHERE holds, as whole conjuncts, `(l IS NULL OR e)` for
\ maybe outer values l1..lk that its triples' indexed columns meet, l always
\ bound inside, splits by the first bound: `(CASE WHEN l1 IS NOT NULL THEN
\ EXISTS (P1) .. ELSE EXISTS (P0) END)`, its NOT for NOT EXISTS. Pi drops
\ the conditions of l1..l(i-1), true there, writes li's as e, which an index
\ serves, and keeps the later ones; P0 drops all of them, so it reads
\ nothing outside and PostgreSQL reads it once, where a row reaches the
\ ELSE. Its e is not true where its l is NULL, so a row is in one piece; an
\ l met twice leads one WHEN. A meeting in an ON or a derived table stays as
\ it is. A source union at a kept level meets the maybe outer values its
\ group leaves unbound not in its arms but as a FROM item X above, or in the
\ group's WHERE where X joins ungated. Where the k extra pieces' reads would
\ take the reads counted so far past MOST, the EXISTS is written as it would
\ be ungated.
\ A MINUS splits so too, its ELSE false where each variable it shares is gated.
\ A native COALESCE of two unmerged values stays as it is: the planner reads
\ its columns, and the one merging it is named. Each condition but such an
\ X's is written once, a volatile one (RAND, UUID, STRUUID) at each writing.
\ A finder cannot go stale. Only FORGET shrinks a fold relation's list, and
\ it lowers upto to the shift's start; a nested FOLD-ALL folds a new
\ relation, so no FORGET reaches an outer fold's list while its finder is
\ set aside. An owner's finder, taken for one word's loop and given back
\ before it returns, reads a list that is only appended to meanwhile:
\ never shifted, shrunk or freed. So does the tests finder, taken for
\ +FILTERS's loop, given back before an inner +FILTERS takes one and taken
\ again after it. Appends lie at or past upto and are read in before an
\ answer. No list a fold relation held is freed during the fold, so a list
\ at another address is read from 0. A place counts only where the binding
\ there has the variable, so a place a shift, another list or the finder's
\ earlier use left behind reads as none.

require src/lib/sparql/store.f
require src/lib/fmt.f
require src/lib/sparql/syntax.f
require src/lib/sparql/segs.f
require src/lib/sparql/lex.f
require src/lib/vector.f
require src/lib/sparql/iri.f
require src/lib/sparql/pattern.f
require src/lib/sparql/validate.f
require src/lib/sparql/expression.f
require src/lib/sparql/statement.f
require src/lib/sparql/write.f
require src/lib/sparql/emit-plan.f
require src/lib/sparql/region.f
require src/lib/sparql/emit-parameter.f
require src/lib/json/read.f
require src/lib/memory.f
require src/lib/hashmap.f

package SPARQL
private

: NEGATED? ( ^syntax n -- bool ) OP-NEGATED-SET OP? ;

\ Where n more reads pass MOST, throws E-READS gated; ungated, rejects the query once
\ its nests' reads together pass MOST, as their planning grows with the square of depth.
: CHECK-READS ( ^plan n -- )
   {: plan more:n :}
   plan PLAN-GATING @ GATING-GATED GATING-EQ if
      plan PLAN-READS @ more + MOST > if E-READS throw then exit
   then
   plan IN-NEST? 0= if exit then
   plan PLAN-NEST-READS @ more + MOST > if plan MOST-TEXT TOO-MANY then ;

\ Rejects the query where a list of n entries passes MOST-COLUMNS. A gated
\ compile writes no list wider than its ungated one, so it never throws.
: CHECK-WIDTH ( ^plan n -- )
   {: plan n:n :} n MOST-COLUMNS > if plan COLUMNS-TEXT TOO-MANY then ;

\ Counts n more reads.
: COUNT-READS ( ^plan n -- )
   {: plan more:n :} plan more CHECK-READS more plan PLAN-READS +!
   plan IN-NEST? if more plan PLAN-NEST-READS +! then ;

: +READ ( ^plan -- ) 1 COUNT-READS ;

\ Empty heads, the least power of two no fewer than the keys the syntax holds
\ so far.
: NEW-HEADS ( ^ALLOC:allocator ^syntax -- ^VEC:vector<u32> )
   {: al:^ state :}
   state VAR-COUNT state SYNTAX-SERIAL @ + 1+ {: keys:n :}
   1 begin dup keys < while 2 * repeat {: room:n :}
   al room [type] u32 VEC:NEW-N ;

\ No variables, with room for one of each key the syntax holds so far.
: NEW-VARIABLES ( ^ALLOC:allocator ^syntax -- ^VEC:vector<name> )
   {: al:^ state :}
   al 0 [type] name VEC:NEW {: vars:^ :}
   vars state VAR-COUNT state SYNTAX-SERIAL @ + VEC:RESERVE-N vars ;

\ The head of the chain that holds the variables of the frame and key: a
\ frame's keys share one only where their range is wider than the heads.
: VAR-HEAD ( ^VEC:vector<u32> n n -- ^u32 )
   swap $9E3779B97F4A7C15 * +  over VEC:COUNT 1- and  VEC:AT ;

\ Whether the node keeps its variable: a variable or blank node PARSE made.
: KEEPS-VAR? ( ^plan n -- bool )
   {: plan node:n :}
   node plan PLAN-NUMBERS @ VEC:COUNT < 0= if false exit then
   plan TREE node VARIABLE? ;

: NODE-VAR! ( ^plan n n -- )
   {: plan node:n k:n :}
   plan node KEEPS-VAR? 0= if exit then
   k 1+ >U16 plan PLAN-NUMBERS @ node VEC:AT ! ;

\ The variable of the node in the frame, or -1: the one kept for the node if
\ it is the frame's, as a name has one per frame; else along its chain.
: FIND-IN ( ^plan n n -- n )
   {: plan node:n frame:n :}
   plan PLAN-NUMBERS @ {: numbers:^ :}
   plan PLAN-VARIABLES @ {: vars:^ :}
   plan node KEEPS-VAR? if
      numbers node VEC:AT @ 1- {: k:n :}
      k 0 >= if
         vars k VEC:AT NAME-FRAME @ frame = if k exit then
      then
   then
   plan TREE node NODE-NAME {: key:n label:str :}
   plan PLAN-HEADS @ frame key VAR-HEAD @ 1-
   begin dup 0 >= while
      vars over VEC:AT {: v:^ :}
      \ Only blank nodes PARSE labelled share a key, 0.
      v NAME-KEY @ key = if v NAME-FRAME @ frame = if
         key 0<> if true else v NAME-LABEL @ label STR:= then
         if dup plan node rot NODE-VAR! exit then
      then then
      drop v NAME-PREV @
   repeat ;

\ Makes variable k, the newest, the head of its chain; where there would be
\ more variables than heads, first doubles the heads and links every older
\ one again, oldest first.
: LINK-VAR ( ^plan n -- )
   {: plan k:n :}
   plan PLAN-HEADS @ {: heads:^ :}
   k heads VEC:COUNT = if
      heads 0 VEC:RESIZE  heads k 2 * VEC:RESIZE-N
      k 0 ?do plan i recurse loop
   then
   plan PLAN-VARIABLES @ k VEC:AT {: v:^ :}
   heads v NAME-FRAME @ v NAME-KEY @ VAR-HEAD
   dup @ 1- v NAME-PREV !  k 1+ >U32 swap ! ;

\ The variable of the node in the frame, added if new.
: VAR-IN ( ^plan n n -- n )
   {: plan node:n frame:n :}
   plan node frame FIND-IN {: k:n :}
   k 0 >= if k exit then
   plan +READ
   plan PLAN-VARIABLES @ {: vars:^ :}
   vars VEC:PUSH {: v:^ :}
   plan TREE node NODE-NAME v NAME-LABEL ! v NAME-KEY ! frame v NAME-FRAME !
   plan vars VEC:COUNT 1- LINK-VAR
   plan node vars VEC:COUNT 1- NODE-VAR!
   vars VEC:COUNT 1- ;

: VAR ( ^plan n -- n )
   {: plan node:n :}
   plan node plan PLAN-FRAME @ VAR-IN ;

\ The number of the first of count new aliases, each counted a read.
: TAKE-ALIASES ( ^plan n -- n )
   {: plan count:n :}
   count 0 ?do plan +READ loop
   plan PLAN-SERIAL @ 1+ count plan PLAN-SERIAL +! ;

\ The alias of number k, `tK`.
: ALIAS-AT ( ^plan n -- str )
   {: plan k:n :} plan TREE s" t" k FMT:INT$ JOIN$ ;

\ K of an alias `tK`, -1 for any other text.
: ALIAS-NUMBER ( str -- n ) [char] t LETTER-NUMBER ;

: NEXT-ALIAS ( ^plan -- str ) dup 1 TAKE-ALIASES ALIAS-AT ;

\ The next alias, uncounted by MOST, of a FROM item's values or of a CTE, a
\ level's fence or a fenced item, whose readers, items or fence count their
\ own, or of a fence's empty row: a fence lowers the planner's memory.
: NAMING-ALIAS ( ^plan -- str )
   {: plan :} 1 plan PLAN-SERIAL +! plan plan PLAN-SERIAL @ ALIAS-AT ;

\ Head n's CTE; its first ask puts the head first in the statement's
\ WITH, where no column or qualifier the statement writes is in scope.
: HEAD-CTE ( ^plan n -- ^cte )
   {: plan k:n :}
   plan PLAN-HEAD-CTES @ k VEC:AT {: at:^ :}
   at @ MATCH nullable none OF ENDOF some OF exit ENDOF ;MATCH
   plan NAMING-ALIAS {: name:str :}
   plan PLAN-STORE @ STORE-HEADS @ k VEC:AT @ {: f:str :}
   plan PLAN-STATEMENT @ {: ts:^ :} ts NEW-REL {: body:^ :}
   body s" (SELECT * FROM " +SQL body f +TEXT body s" )" +SQL
   ts TEXTS-AL @ plan PLAN-CTES @ name CTE-AS-INLINED body +CTE-FIRST
   dup NULLABLE:SOME at ! ;

\ Appends head n's WITH name, its copies F's bytes less the name's, as F
\ written in place would make them.
: +HEAD ( ^plan ^rel n -- )
   {: plan v:^ k:n :}
   plan k HEAD-CTE {: c:^ :}
   v c +CTE-NAME
   plan PLAN-STORE @ STORE-HEADS @ k VEC:AT @ STR:LEN c CTE-NAME @ STR:LEN -
   v +COPIES ;

\ Appends the origin's `rows` F: its head's name where it has one, which
\ is no call, else a call by its one rel in the statement.
: +ROWS-F ( ^plan ^rel ^origin -- )
   {: plan v:^ o:^ :}
   o ORIGIN-HEAD @ {: h:n :}
   h 0< 0= if plan v h +HEAD exit then
   o ORIGIN-CALL @ {: k:n :}
   k 0< if v o ORIGIN-ROWS @ +TEXT exit then
   plan PLAN-CALLS @ k VEC:AT {: r:^ :}
   r CALL-READ-REL @ NULLABLE:SOME? 0= if
      plan PLAN-STORE @ STORE-CALLS @ k VEC:AT {: c:^ :}
      plan PLAN-STATEMENT @ NEW-REL {: w:^ :}
      plan w c +ROWS-CALL  w NULLABLE:SOME r CALL-READ-REL !
   then v r CALL-READ-REL @ END-OPEN ;

\ The next alias, for a read of the source, and its rows read where the
\ source has `rows`, in the statement's allocator: no region's end frees it.
: NEXT-READ-ALIAS ( ^plan ^source -- str )
   {: plan src:^ :}
   plan 1 TAKE-ALIASES {: k:n :} plan k ALIAS-AT {: alias:str :}
   src SOURCE-ORIGIN @ ORIGIN-ROWS @ STR:LEN 0= if alias exit then
   plan PLAN-STATEMENT @ {: ts:^ :}
   ts TEXTS-AL @ [type] rows-read ALLOC:NEW {: r:^ :}
   plan PLAN-ROWS-READS @ r ROWS-READ-NEXT !  k r ROWS-READ-NUMBER !
   NULLABLE:NONE r ROWS-READ-FIRST !  NULLABLE:NONE r ROWS-READ-LAST !
   ts NEW-REL r ROWS-READ-LIST !
   r NULLABLE:SOME plan PLAN-ROWS-READS ! alias ;

\ The rows read record of the alias; aliases are taken by rising number, so
\ the plan's list runs by falling number.
: ROWS-READ-OF ( ^plan str -- nullable<rows-read> )
   {: plan alias:str :}
   plan PLAN-ROWS-READS @ {: list :}
   list NULLABLE:SOME? 0= if NULLABLE:NONE exit then
   alias ALIAS-NUMBER {: k:n :}
   k 0< if NULLABLE:NONE exit then
   list begin MATCH nullable
      none OF NULLABLE:NONE exit ENDOF
      some OF {: r:^ :}
         r ROWS-READ-NUMBER @ k = if r NULLABLE:SOME exit then
         r ROWS-READ-NUMBER @ k < if NULLABLE:NONE exit then
         r ROWS-READ-NEXT @
      ENDOF
   ;MATCH again ;

\ The newest fence from first on that holds alias number k. A fence closes
\ after the aliases it holds are taken, so the fences fall by number.
: FENCE-HOLDING ( nullable<kept-fence> n -- nullable<kept-fence> )
   {: first k:n :}
   k 0< if NULLABLE:NONE exit then
   first begin MATCH nullable
      none OF NULLABLE:NONE exit ENDOF
      some OF {: g:^ :}
         g KEPT-FENCE-NUMBER @ k < if NULLABLE:NONE exit then
         g KEPT-FENCE-LOW @ k <= if g NULLABLE:SOME exit then
         g KEPT-FENCE-NEXT @
      ENDOF
   ;MATCH again ;

\ What holds the alias past the fences from first on: the newest of them that
\ holds it, which hides its rows read, else its rows read.
: READ-HOLDING ( ^plan nullable<kept-fence> str -- read-holder )
   {: plan first alias:str :}
   first NULLABLE:SOME? if
      first alias ALIAS-NUMBER FENCE-HOLDING MATCH nullable
         none OF ENDOF
         some OF READ-HOLDER-FENCE exit ENDOF
      ;MATCH
   then
   plan alias ROWS-READ-OF MATCH nullable
      none OF READ-HOLDER-NONE ENDOF
      some OF READ-HOLDER-ROWS ENDOF
   ;MATCH ;

: LEN ( nullable<VEC:vector<t>> -- n )
   MATCH nullable none OF 0 ENDOF some OF VEC:COUNT ENDOF ;MATCH ;

\ Whether a and b are one list, or both none.
: SAME-LIST? ( nullable<VEC:vector<t>> nullable<VEC:vector<t>> -- bool )
   {: a b :}
   a MATCH nullable
      none OF b NULLABLE:SOME? 0= ENDOF
      some OF {: x:^ :}
         b MATCH nullable none OF false ENDOF some OF x = ENDOF ;MATCH
      ENDOF
   ;MATCH ;

\ No bindings, with room for n.
: BINDINGS-IN ( ^ALLOC:allocator n -- ^VEC:vector<binding> )
   {: al:^ k:n :}
   al 0 [type] binding VEC:NEW {: list:^ :}
   list k VEC:RESERVE-N list ;

: NEW-BINDINGS ( ^plan n -- ^VEC:vector<binding> )
   {: plan k:n :} plan AL k BINDINGS-IN ;

\ r becomes the FROM and the WHERE, every other field but its bindings
\ cleared; its emptiness, its met and substituted bits and its trail stay.
: RESET-RELATION ( ^rel ^clause ^relation -- )
   {: from:^ where:^ r:^ :}
   from r RELATION-FROM ! s" " r RELATION-TABLE ! where r RELATION-WHERE !
   NULLABLE:NONE r RELATION-ROWS ! NULLABLE:NONE r RELATION-SUBJECTS !
   NULLABLE:NONE r RELATION-INSIDE ! NULLABLE:NONE r RELATION-BRANCHES !
   false r RELATION-JOINED! false r RELATION-PARENS!
   false r RELATION-WHOLE! false r RELATION-CLOSED!
   HELD-TRIPLE-NONE r RELATION-TRIPLE ! 0 r RELATION-GROUPED !
   NULL-PTR r RELATION-READ ! 0 r RELATION-TABLES ! 0 r RELATION-JOINS c! ;

\ r becomes the FROM, the WHERE and the bindings, as RESET-RELATION leaves
\ the rest.
: INIT-RELATION ( ^rel ^clause ^VEC:vector<binding> ^relation -- )
   {: from:^ where:^ bs:^ r:^ :}
   bs r RELATION-BINDINGS ! NULLABLE:NONE r RELATION-TRAIL !
   from where r RESET-RELATION ;

\ Appends the join to r's FROM before its next item, which an empty FROM
\ starts with no join.
: +JOIN ( ^relation str -- )
   {: r:^ t:str :}
   r RELATION-FROM @ {: from:^ :}
   from EMPTY? if exit then
   r RELATION-JOINS c@ 1+ 255 min >U8 r RELATION-JOINS c!
   from t +SQL true r RELATION-JOINED! true r RELATION-PARENS! ;

: RELATION-IN ( ^ALLOC:allocator ^rel ^clause ^VEC:vector<binding>
      -- ^relation )
   {: al:^ from:^ where:^ bs:^ :}
   al [type] relation ALLOC:NEW {: r:^ :}
   from where bs r INIT-RELATION r ;

\ Branches in al of the source.
: NEW-BRANCHES ( ^ALLOC:allocator branch-source<relation,item>
      -- ^branches )
   {: al:^ src :}
   al [type] branches ALLOC:NEW {: b:^ :}
   src b BRANCHES-SOURCE ! NULLABLE:NONE b BRANCHES-COLUMNS !
   NULLABLE:NONE b BRANCHES-JOINED ! NULLABLE:NONE b BRANCHES-MEETS !
   false b BRANCHES-ONCE !  -1 b BRANCHES-SCREEN !  b ;

: RELATION-OF ( ^plan ^rel ^clause ^VEC:vector<binding>
      -- ^relation )
   {: plan from:^ where:^ bs:^ :} plan AL from where bs RELATION-IN ;

\ An empty relation; its FROM, of the leaves, ends with the innermost frame.
: NEW-RELATION ( ^plan -- ^relation )
   {: plan :}
   plan plan PLAN-LEAVES @ NEW-REL plan NEW-CLAUSE plan 0 NEW-BINDINGS
   RELATION-OF ;

\ b reads no slot or VALUES column's key and, unless kept, no column
\ with a digest or fragments.
: UNKEYED ( ^binding bool -- )
   {: b:^ kept:bool :} NULLABLE:NONE b BINDING-SLOT ! s" " b BINDING-ALIAS !
   NULLABLE:NONE b BINDING-DATA !
   kept 0= if s" " b BINDING-DIGEST ! s" " b BINDING-FRAGMENTS ! then ;

\ b binds var in the shape to sql and the term, always, unmerged, no column,
\ through no key.
: SET-BINDING ( ^binding n n ^rel str -- )
   {: b:^ var:n shape:n sql:^ term:str :}
   var >U32 b BINDING-VAR ! shape b BINDING-SHAPE !
   sql b BINDING-SQL ! term b BINDING-TERM !
   1 >U16 b BINDING-FLAGS ! 0 >U16 b BINDING-SCREEN !
   NULLABLE:NONE b BINDING-SPREAD ! b false UNKEYED ;

\ Appends a binding as SET-BINDING fills it.
: BIND ( ^VEC:vector<binding> n n ^rel str -- )
   {: list:^ var:n shape:n sql:^ term:str :}
   list VEC:PUSH var shape sql term SET-BINDING ;

\ The index of variable n's first binding in the list, or -1.
: FIND-VAR ( ^VEC:vector<binding> n -- n )
   {: list:^ var:n :}
   list VEC:COUNT 0 ?do
      list i VEC:AT BINDING-VAR @ var = if i unloop exit then
   loop -1 ;

\ Each variable's FIND-VAR in the list plus one, 0 where the list binds it
\ not, in one walk; in the work arena.
: VAR-PLACES ( ^plan ^VEC:vector<binding> -- ^VEC:vector<n> )
   {: plan list:^ :}
   plan WORK-AL plan PLAN-VARIABLES @ VEC:COUNT [type] n VEC:NEW-N {: at:^ :}
   list VEC:COUNT 0 ?do
      at list i VEC:AT BINDING-VAR @ VEC:AT {: p:^ :}
      p @ 0= if i 1+ p ! then
   loop at ;

\ Each variable's last place in the list plus one, 0 where the list binds
\ it not, in one walk; in the work arena.
: VAR-ENDS ( ^plan ^VEC:vector<binding> -- ^VEC:vector<u16> )
   {: plan list:^ :}
   plan WORK-AL plan PLAN-VARIABLES @ VEC:COUNT [type] u16 VEC:NEW-N {: at:^ :}
   list VEC:COUNT 0 ?do
      i 1+ >U16 at list i VEC:AT BINDING-VAR @ VEC:AT !
   loop at ;

\ Variable n's FIND-VAR in the list VAR-PLACES walked: -1 for one made since.
: VAR-PLACE ( ^VEC:vector<n> n -- n )
   {: at:^ var:n :}
   var at VEC:COUNT < if at var VEC:AT @ 1- else -1 then ;

\ A finder of bs: the newest given back, else a new one.
: NEW-FINDER ( ^plan ^VEC:vector<binding> -- ^finder )
   {: plan bs:^ :}
   plan PLAN-FINDERS @ MATCH nullable
      none OF
         plan OWN-REGION REGION-ALLOCATOR {: al:^ :}
         al [type] finder ALLOC:NEW {: x:^ :}
         plan PLAN-VARIABLES @ VEC:COUNT {: n:n :}
         al n [type] u16 VEC:NEW-N x FINDER-PLACES ! x
      ENDOF
      some OF {: x:^ :} x FINDER-NEXT @ plan PLAN-FINDERS ! x ENDOF
   ;MATCH {: x:^ :}
   bs x FINDER-LIST !  0 x FINDER-UPTO ! x ;

\ The finder of bs where +FILTERS tests it, else none.
: TESTS-FINDER ( ^plan ^VEC:vector<binding> -- nullable<finder> )
   {: plan bs:^ :}
   plan PLAN-TESTING @ MATCH nullable
      none OF NULLABLE:NONE ENDOF
      some OF {: x:^ :}
         x FINDER-LIST @ bs = if x NULLABLE:SOME else NULLABLE:NONE then
      ENDOF
   ;MATCH ;

\ The fold's finder where bs is its relation's bindings and a finder exists
\ or bs holds more than WALK-MOST; else TESTS-FINDER.
: FINDER ( ^plan ^VEC:vector<binding> -- nullable<finder> )
   {: plan bs:^ :}
   plan PLAN-FOLDING @ MATCH folding
      outside OF plan bs TESTS-FINDER ENDOF
      joining OF {: r:^ :}
         r RELATION-BINDINGS @ bs <> bs VEC:COUNT WALK-MOST <= or
         if plan bs TESTS-FINDER exit then
         plan bs NEW-FINDER {: x:^ :}
         r x FOLDING-INDEXED plan PLAN-FOLDING !  x NULLABLE:SOME
      ENDOF
      indexed OF {: r:^ x:^ :}
         r RELATION-BINDINGS @ bs <> if plan bs TESTS-FINDER exit then
         x NULLABLE:SOME
      ENDOF
   ;MATCH ;

\ FIND-VAR of the variable in bs through x.
: FIND-THROUGH ( ^finder ^VEC:vector<binding> n -- n )
   {: x:^ bs:^ var:n :}
   x FINDER-LIST @ bs <> if bs x FINDER-LIST ! 0 x FINDER-UPTO ! then
   x FINDER-PLACES @ {: at:^ :}
   bs VEC:COUNT {: count:n :}
   count x FINDER-UPTO @ ?do
      bs i VEC:AT BINDING-VAR @ {: v:n :}
      v at VEC:COUNT >= if at v 1+ VEC:RESIZE-N then
      at v VEC:AT {: p:^ :} p @ {: q:n :}
      q 0<> if q 1- i < else false then
      if bs q 1- VEC:AT BINDING-VAR @ v = else false then
      0= if i 1+ >U16 p ! then
   loop count x FINDER-UPTO !
   var at VEC:COUNT < if at var VEC:AT @ else 0 then {: p:n :}
   p 0<> if p count <= else false then
   if bs p 1- VEC:AT BINDING-VAR @ var = else false then
   if p 1- else -1 then ;

\ FIND-VAR of the variable in bs through f, else through the finder FINDER
\ gives now, which a loop appending to bs meets once bs passes WALK-MOST.
: FIND-BY ( ^plan nullable<finder> ^VEC:vector<binding> n -- n )
   {: plan f bs:^ var:n :}
   f MATCH nullable
      none OF plan bs FINDER ENDOF
      some OF drop f ENDOF
   ;MATCH MATCH nullable
      none OF bs var FIND-VAR ENDOF
      some OF bs var FIND-THROUGH ENDOF
   ;MATCH ;

\ FIND-VAR of the variable in bs, through FINDER's finder where it gives one.
: FIND-PLACE ( ^plan ^VEC:vector<binding> n -- n )
   {: plan bs:^ var:n :} plan NULLABLE:NONE bs var FIND-BY ;

\ FIND-PLACE's place of the variable in bs and an end bs binds it not from:
\ the place's next where FINDER gives a finder, whose list binds each
\ variable once, else the count.
: FIND-SPAN ( ^plan ^VEC:vector<binding> n -- n n )
   {: plan bs:^ var:n :}
   plan bs FINDER MATCH nullable
      none OF bs var FIND-VAR bs VEC:COUNT ENDOF
      some OF {: x:^ :} x bs var FIND-THROUGH {: k:n :} k k 1+ ENDOF
   ;MATCH ;

\ bs's bindings from k on moved: the fold's finder of bs reads them again.
: LOWERED ( ^plan ^VEC:vector<binding> n -- )
   {: plan bs:^ k:n :}
   plan PLAN-FOLDING @ MATCH folding
      outside OF ENDOF
      joining OF drop ENDOF
      indexed OF nip {: x:^ :}
         x FINDER-LIST @ bs = if x FINDER-UPTO @ k min x FINDER-UPTO ! then
      ENDOF
   ;MATCH ;

\ A finder of bs for a loop that grows it to at most n bindings; none where
\ n is at most WALK-MOST or bs is the fold relation's, which FINDER serves.
: LIST-FINDER ( ^plan ^VEC:vector<binding> n -- nullable<finder> )
   {: plan bs:^ n:n :}
   n WALK-MOST <= if NULLABLE:NONE exit then
   plan PLAN-FOLDING @ MATCH folding
      outside OF false ENDOF
      joining OF RELATION-BINDINGS @ bs = ENDOF
      indexed OF drop RELATION-BINDINGS @ bs = ENDOF
   ;MATCH if NULLABLE:NONE exit then
   plan bs NEW-FINDER NULLABLE:SOME ;

\ Gives the finder back to the plan.
: END-FINDER ( ^plan nullable<finder> -- )
   {: plan f :}
   f MATCH nullable
      none OF ENDOF
      some OF {: x:^ :}
         plan PLAN-FINDERS @ x FINDER-NEXT !
         x NULLABLE:SOME plan PLAN-FINDERS !
      ENDOF
   ;MATCH ;

\ FIND-VAR in a list that may be none, which binds nothing.
: FIND-COLUMN ( nullable<VEC:vector<binding>> n -- n )
   {: list var:n :}
   list MATCH nullable none OF -1 ENDOF some OF var FIND-VAR ENDOF ;MATCH ;

\ Whether any layer of the scope binds a variable.
: BINDS-ANY? ( nullable<layer> -- bool )
   begin
      MATCH nullable
         none OF NULLABLE:NONE false ENDOF
         some OF {: l:^ :}
            l LAYER-BINDINGS @ VEC:COUNT 0<> if true exit then
            l LAYER-UNDER @ true
         ENDOF
      ;MATCH
   while repeat drop false ;

\ Whether the text compiled now reads no enclosing row: no EXISTS or MINUS
\ around it substitutes a binding or is volatile.
: ROW-FREE? ( ^plan -- bool )
   {: plan :}
   plan PLAN-OUTER @ BINDS-ANY? 0= plan PLAN-ROW @ STR:LEN 0= and ;

: SHAPE@ ( ^plan n -- ^shape )
   {: plan k:n :} plan PLAN-STORE @ STORE-SHAPES @ k VEC:AT ;

: SOURCE@ ( ^plan n -- ^source )
   {: plan k:n :} plan PLAN-STORE @ STORE-SOURCES @ k VEC:AT ;

\ Appends `(` after the name of a function PostgreSQL may inline: a store's
\ or a LANGUAGE sql one of the runtime's.
: +OPEN-INLINED ( ^rel -- ) s" (" +SQL ;

\ Appends `f(`, opening a call +OPEN-INLINED opens.
: +OPEN-CALL ( ^rel str -- ) {: v:^ f:str :} v f +SQL v +OPEN-INLINED ;

\ Appends `f(a)`.
: +CALL ( ^rel str str -- )
   {: v:^ f:str a:str :}
   v f +OPEN-CALL v a +SQL v s" )" +SQL ;

\ Appends `f(` the rel `)`.
: +APPLY ( ^rel str ^rel -- )
   {: v:^ f:str a:^ :}
   v f +OPEN-CALL v a +REL v s" )" +SQL ;

\ Appends the binding's value.
: +BINDING ( ^rel ^binding -- ) BINDING-SQL @ +REL ;

\ Appends `f(` the binding's value `)`.
: +CALL-OF ( ^rel str ^binding -- )
   {: v:^ f:str b:^ :}
   v f +OPEN-CALL v b +BINDING v s" )" +SQL ;

\ Appends `f(` the term node's parameter `)`.
: +CALL-TERM ( ^plan ^rel str n -- )
   {: plan v:^ f:str node:n :}
   v f +OPEN-CALL plan v node +TERM-ARG v s" )" +SQL ;

\ Appends the binding's value as a JSONB term.
: +TERM ( ^plan ^rel ^binding -- )
   {: plan v:^ b:^ :}
   b BINDING-SHAPE @ {: shape:n :}
   shape 0< if v b +BINDING exit then
   v plan shape SHAPE@ SHAPE-OUT @ b +CALL-OF ;

\ The shape's root: itself when it is within none.
: ROOT ( ^plan n -- n ) SHAPE@ SHAPE-ROOT @ ;

: ROOT-OF ( ^plan [ ^plan n -- bool ] -- n )
   {: plan q :}
   plan PLAN-STORE @ STORE-SHAPES @ VEC:COUNT 0 ?do
      plan i ROOT i = if
         plan i q execute if i unloop exit then
      then
   loop GENERIC ;

\ Whether x and y are shapes of one root.
: ONE-ROOT? ( ^plan n n -- bool )
   {: plan x:n y:n :}
   x 0< y 0< or if false exit then
   plan x ROOT plan y ROOT = ;

\ The form of x and y, shapes of one root: their shape, else the root.
: UNITED ( ^plan n n -- n )
   {: plan x:n y:n :}
   x y = if x else plan x ROOT then ;

: HAS-CLASS? ( ^plan n class -- bool )
   {: plan k:n c:class :}
   plan k SHAPE@ SHAPE-CLASS @ c CLASS-EQ ;

: NUMBERS? ( ^plan n -- bool ) CLASS-NUMBERS HAS-CLASS? ;

\ Whether d is xsd:decimal or a type derived from it.
: DECIMAL-TYPE? ( str -- bool )
   {: d:str :} s" http://www.w3.org/2001/XMLSchema#" {: xsd:str :}
   d xsd STR:STARTS-WITH? 0= if false exit then
   d xsd STR:LEN d STR:LEN xsd STR:LEN - STR:SLICE {: name:str :}
   name STR:LEN 0= if false exit then
   s" decimal integer nonPositiveInteger negativeInteger long int short byte nonNegativeInteger unsignedLong unsignedInt unsignedShort unsignedByte positiveInteger"
   name LISTED name STR:= ;

: FLOAT-TYPE? ( str -- bool )
   {: d:str :}
   d XSD-FLOAT$ STR:=
   d XSD-DOUBLE$ STR:= or ;

\ Whether d is a datatype sparql.numeric's CASE lists.
: NUMERIC-TYPE? ( str -- bool )
   {: d:str :} d DECIMAL-TYPE? d FLOAT-TYPE? or ;

: BOOL>SQL ( bool -- str ) if s" true" else s" false" then ;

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
   state call OP-ISNUMERIC OP? if plan k NUMERIC-ANSWER$ exit then
   state call NODE-OP@ OP-ISIRI OP-ISURI BETWEEN? {: iri:bool :}
   state call OP-ISLITERAL OP? {: literal:bool :}
   plan k SHAPE@ SHAPE-HOLDS @ MATCH holds
      any OF s" " ENDOF
      uris OF iri BOOL>SQL ENDOF
      literals OF drop literal BOOL>SQL ENDOF
   ;MATCH ;

: DATATYPE-CALL? ( ^syntax n -- bool )
   {: state e:n :}
   state e NODE-K N-CALL <> if false exit then
   state e OP-DATATYPE OP? ;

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

\ The call whose one argument test t asks about: t for a kind test, the
\ DATATYPE operand of `=` or `!=` with an IRI; 0 for another test.
: TEST-CALL ( ^plan n -- n )
   {: plan t:n :} plan TREE {: state :}
   state t NODE-K N-CALL = if
      state t NODE-OP@ OP-ISIRI OP-ISNUMERIC BETWEEN?
      if t else 0 then exit
   then
   state t NODE-K N-BINARY <> if 0 exit then
   state t NODE-OP@ OP-EQ OP-NE BETWEEN? 0= if 0 exit then
   plan t DATATYPE-PAIR drop ;

\ Test t's answer, SQL, where the argument of its TEST-CALL has shape k;
\ empty where k's holds settle none.
: SHAPE-TEST$ ( ^plan n n -- str )
   {: plan t:n k:n :} plan TREE {: state :}
   state t NODE-K N-CALL = if plan t k KIND-ANSWER$ exit then
   plan t DATATYPE-PAIR nip {: c:n :}
   plan k SHAPE@ SHAPE-HOLDS @ MATCH holds
      any OF s" " ENDOF
      uris OF s" " ENDOF
      literals OF {: list:^ :}
         list state c WHOLE-IRI$ state t OP-NE OP? DATATYPE-EQUAL$
      ENDOF
   ;MATCH ;

\ The argument, 1 or 2, an IF chooses by its test's answer a; 0 for an
\ empty a.
: ANSWER-CHOICE ( str -- n )
   {: a:str :}
   a s" true" STR:= if 1 exit then
   a s" false" STR:= if 2 else 0 then ;

\ The place of the `"` closing the JSON string t opens at at.
: STRING-END ( str n -- n )
   {: t:str at:n :}
   at 1+ begin t STR:DATA over + c@ dup [char] " <> while
      [char] \ = if 1+ then 1+
   repeat drop ;

: STRING-READ ( ^JSON:cursor str ^VEC:vector<u8> -- str )
   {: c:^ text:str buf:^ :}
   c text JSON:READ-INIT JSON:READ-NEXT drop buf JSON:READ-STR {: out:str :}
   JSON:READ-FINISH out ;

: CURSOR-STRING ( ^JSON:cursor str ^VEC:vector<u8> -- str )
   {: c:^ text:str buf:^ :}
   [: c text buf STRING-READ ;] [: c JSON:READ-DISPOSE ;] finally ;

\ The JSON string text, quotes included, decoded into the buffer.
: DECODED$ ( str ^VEC:vector<u8> -- str )
   {: text:str buf:^ :}
   [type] JSON:cursor [: text buf CURSOR-STRING ;] MEM:WITH-RECORD ;

\ The value of term text t, decoded into the plan's buffer where it holds
\ an escape.
: KNOWN-VALUE ( ^plan str bool -- str )
   {: plan t:str uri:bool :}
   uri if s\" {\"type\":\"uri\",\"value\":"
   else s\" {\"type\":\"literal\",\"value\":" then
   STR:LEN {: at:n :}  \ the value's opening `"`
   t at STRING-END {: end:n :}
   t at 1+ end at - 1- STR:SLICE {: value:str :}
   value 92 CHAR-OFF value STR:LEN = if value exit then
   t at end at - 1+ STR:SLICE plan PLAN-KNOWN-TEXT @ DECODED$ ;

\ The known term's text as the keys text names it, valid until the next
\ call, for an IRI or a plain xsd:string.
: KNOWN-TEXT$ ( ^plan ^known-term -- str )
   {: plan term:^ :}
   term KNOWN-TERM-NODE @ {: node:n :}
   term KNOWN-TERM-URI @ {: uri:bool :}
   node 0< if plan term KNOWN-TERM-JSON @ uri KNOWN-VALUE exit then
   uri 0= if plan TREE node TEXT$ exit then
   plan TREE node plan PLAN-KNOWN-TEXT @ IRI-NAME ;

: IRI-OR-PLAIN? ( ^known-term -- bool )
   {: term:^ :}
   term KNOWN-TERM-URI @ if true exit then
   term KNOWN-TERM-DATATYPE @
   XSD-STRING$ STR:= ;

\ Whether a shape's values list the term.
: VALUES-LIST? ( ^plan ^VEC:vector<member> ^known-term -- bool )
   {: plan list:^ term:^ :}
   term IRI-OR-PLAIN? 0= if false exit then
   list plan term KNOWN-TEXT$ SET-LISTS? ;

\ Whether shape k holds the term.
: HOLDS? ( ^plan n ^known-term -- bool )
   {: plan k:n term:^ :}
   plan k SHAPE@ {: sh:^ :}
   sh SHAPE-VALUES @ MATCH nullable
      none OF true ENDOF
      some OF plan swap term VALUES-LIST? ENDOF
   ;MATCH 0= if false exit then
   sh SHAPE-HOLDS @ MATCH holds
      any OF true ENDOF
      uris OF term KNOWN-TERM-URI @ ENDOF
      literals OF {: list:^ :}
         term KNOWN-TERM-URI @ if false
         else list term KNOWN-TERM-DATATYPE @ LISTED$? then
      ENDOF
   ;MATCH ;

: STRINGS? ( ^plan n -- bool ) CLASS-STRINGS HAS-CLASS? ;

: BOOLEANS? ( ^plan n -- bool ) CLASS-BOOLEANS HAS-CLASS? ;

\ Whether the text is `true` or `false`, the form a boolean shape's terms
\ take: its `in` of `1` or `0` is NULL, which the generic call finds equal.
: BOOLEAN-TEXT? ( str -- bool )
   {: t:str :} t s" true" STR:= t s" false" STR:= or ;

\ Whether the text is an integer's in canonical form, of at most numeric's
\ 131,072 digits before the point.
: INTEGER-TEXT? ( str -- bool )
   {: t:str :}
   t s" -" STR:STARTS-WITH? if 1 else 0 then {: sign:n :}
   t sign t STR:LEN sign - STR:SLICE {: d:str :}
   d STR:LEN 0= d STR:LEN 131072 > or if false exit then
   d STR:DATA c@ [char] 0 = if t STR:LEN 1 = exit then
   d STR:LEN 0 ?do
      d STR:DATA i + c@ {: c:n :}
      c [char] 0 < c [char] 9 > or if false unloop exit then
   loop true ;

\ Whether shape k's `in` and `out` keep the exact term: a string, a
\ canonical xsd:integer, `true` or `false`.
: KEEPS? ( ^plan n ^known-term -- bool )
   {: plan k:n term:^ :}
   plan k term HOLDS? 0= if false exit then
   plan k STRINGS? if true exit then
   plan k BOOLEANS? if plan term KNOWN-TEXT$ BOOLEAN-TEXT? exit then
   plan k NUMBERS? 0= if false exit then
   term KNOWN-TERM-DATATYPE @ XSD-INTEGER$ STR:=
   plan term KNOWN-TEXT$ INTEGER-TEXT? and ;

\ Appends the query's constant term as `$j::type`, $j its text, where shape
\ k keeps it, so the type's input reads it, not k's `in`; answers whether.
\ No keeping shape holds an IRI, so the text is a literal's in the syntax
\ tree, which outlives the plan.
: +TYPED? ( ^plan ^rel n ^known-term -- bool )
   {: plan v:^ k:n term:^ :}
   plan k term KEEPS? 0= if false exit then
   plan v plan term KNOWN-TEXT$ +TEXT-ARG
   v s" ::" +SQL v plan k SHAPE@ SHAPE-TYPE @ +SQL true ;

\ A known term's text is its Results JSON object; a value writes `"` as `\"`,
\ and a tag or datatype holds no `"` or `\`.
: TEXT-KNOWN ( ^plan str -- ^known-term )
   {: plan t:str :}
   plan PLAN-CONSTANT {: term:^ :}
   t s\" {\"type\":\"uri\"" STR:STARTS-WITH? {: uri:bool :}
   uri term KNOWN-TERM-URI !
   -1 term KNOWN-TERM-NODE !  t term KNOWN-TERM-JSON !
   uri if s" " term KNOWN-TERM-DATATYPE ! term exit then
   t STR:LEN 2 - {: close:n :}  \ the last string's closing `"`
   close begin 1- t STR:DATA over + c@ [char] " = until {: open:n :}
   t 0 open 1+ STR:SLICE {: before:str :}
   before s\" ,\"datatype\":\"" STR:ENDS-WITH? if
      t open 1+ close open - 1- STR:SLICE
   else before s\" ,\"xml:lang\":\"" STR:ENDS-WITH? if
      s" http://www.w3.org/1999/02/22-rdf-syntax-ns#langString"
   else XSD-STRING$ then then
   term KNOWN-TERM-DATATYPE ! term ;

\ Whether shape k holds the known term.
: HOLDS-KNOWN? ( ^plan n str -- bool )
   {: plan k:n t:str :}
   plan k plan t TEXT-KNOWN HOLDS? ;

\ Whether it appended description constant y, its sql its own, as
\ `E'text'::type` in the type of shape k that keeps it.
: +OWN-TYPED? ( ^plan ^rel n ^binding -- bool )
   {: plan v:^ k:n y:^ :}
   y BINDING-LITERAL? 0= if false exit then
   plan y BINDING-TERM @ TEXT-KNOWN {: term:^ :}
   plan k term KEEPS? 0= if false exit then
   v plan term KNOWN-TEXT$ +TERM-STRING
   v s" ::" +SQL v plan k SHAPE@ SHAPE-TYPE @ +SQL true ;

\ Whether shape x is within shape y, directly or through parts.
: WITHIN? ( ^plan n n -- bool )
   {: plan x:n y:n :}
   plan x SHAPE@ SHAPE-PARENT @
   begin dup 0< 0= while
      dup y = if drop true exit then
      plan swap SHAPE@ SHAPE-PARENT @
   repeat drop false ;

\ Whether shape x, term s and shape y, term t can hold one term: equal terms,
\ a shape and a term it holds, a shape and itself or one it is within.
: KINDS-COMPATIBLE? ( ^plan n str n str -- bool )
   {: plan x:n s:str y:n t:str :}
   x GENERIC = y GENERIC = or if true exit then
   x KNOWN = y KNOWN = and if s t STR:= exit then
   x KNOWN = if plan y s HOLDS-KNOWN? exit then
   y KNOWN = if plan x t HOLDS-KNOWN? exit then
   x y = if true exit then
   plan x y WITHIN? plan y x WITHIN? or ;

: COMPATIBLE? ( ^plan ^binding ^binding -- bool )
   {: plan a:^ b:^ :}
   plan a BINDING-SHAPE @ a BINDING-TERM @ b BINDING-SHAPE @ b BINDING-TERM @
   KINDS-COMPATIBLE? ;

\ A binding's rank as an anchor: native, then known, then generic.
: RANK ( ^binding -- n )
   BINDING-SHAPE @ {: shape:n :}
   shape -1 > if 2 exit then
   shape KNOWN = if 1 else 0 then ;

: LAST ( ^VEC:vector<binding> -- ^binding ) dup VEC:COUNT 1- VEC:AT ;

: COPY-BINDING ( ^binding ^VEC:vector<binding> -- )
   {: b:^ list:^ :}
   list b BINDING-VAR @ b BINDING-SHAPE @ b BINDING-SQL @
   b BINDING-TERM @ BIND list LAST {: c:^ :}
   b BINDING-FLAGS @ >U16 c BINDING-FLAGS !
   b BINDING-SCREEN @ >U16 c BINDING-SCREEN !
   b BINDING-SPREAD @ c BINDING-SPREAD !
   b BINDING-SLOT @ c BINDING-SLOT ! b BINDING-ALIAS @ c BINDING-ALIAS !
   b BINDING-DIGEST @ c BINDING-DIGEST ! b BINDING-DATA @ c BINDING-DATA !
   b BINDING-FRAGMENTS @ c BINDING-FRAGMENTS ! ;

: COPY-SCOPE ( ^ALLOC:allocator ^VEC:vector<binding> -- ^VEC:vector<binding> )
   {: al:^ scope:^ :}
   al scope VEC:COUNT BINDINGS-IN {: copy:^ :}
   scope VEC:COUNT 0 ?do scope i VEC:AT copy COPY-BINDING loop copy ;

: SOURCE-SLOT ( ^source n -- ^slot )
   {: src:^ k:n :}
   k 0= if src SOURCE-S @ exit then
   k 1 = if src SOURCE-P @ exit then
   src SOURCE-O @ ;

\ The column's shape and no term, or known and the term's text.
: SLOT-KIND ( ^slot -- n str )
   {: sl:^ :}
   sl SLOT-TERM? if KNOWN sl SLOT-TEXT @ exit then
   sl SLOT-SHAPE @ s" " ;

\ Appends col to the rows read's columns at place n, which it answers,
\ after own entries of their list.
: +READ-COLUMN ( ^plan ^rows-read str n n -- n )
   {: plan r:^ col:str n:n own:n :}
   plan own n + CHECK-WIDTH
   plan PLAN-STATEMENT @ TEXTS-AL @ [type] read-column ALLOC:NEW {: c:^ :}
   NULLABLE:NONE c READ-COLUMN-NEXT !  col c READ-COLUMN-NAME !
   r ROWS-READ-LAST @ MATCH nullable
      none OF c NULLABLE:SOME r ROWS-READ-FIRST ! ENDOF
      some OF c NULLABLE:SOME swap READ-COLUMN-NEXT ! ENDOF
   ;MATCH
   c NULLABLE:SOME r ROWS-READ-LAST ! n ;

\ col's place in the rows read and true, else the place it would take and
\ false.
: COLUMN-PLACE ( ^rows-read str -- n bool )
   {: r:^ col:str :}
   1 r ROWS-READ-FIRST @ begin MATCH nullable
      none OF false exit ENDOF
      some OF {: n:n c:^ :}
         c READ-COLUMN-NAME @ col STR:= if n true exit then
         n 1+ c READ-COLUMN-NEXT @
      ENDOF
   ;MATCH again ;

\ col's place in the rows read, appended where it has none.
: READ-PLACE ( ^plan ^rows-read str -- n )
   {: plan r:^ col:str :}
   r col COLUMN-PLACE if exit then {: n:n :}
   plan r col n 0 +READ-COLUMN ;

\ The name `vK` of variable K, in the allocator.
: VAR-NAME ( ^ALLOC:allocator n -- str )
   {: al:^ k:n :} al s" v" k FMT:INT$ JOIN-IN$ ;

\ The `vK` under which closed head g selects the column written name, and
\ whether it selects it.
: HEAD-VAR ( ^kept-fence str -- str bool )
   {: g:^ name:str :}
   g KEPT-FENCE-HEADS @ MATCH nullable
      none OF name false exit ENDOF some OF ENDOF
   ;MATCH {: hs:^ :}
   hs VEC:COUNT 0 ?do
      hs i VEC:AT {: h:^ :}
      h HEAD-COLUMN-SQL @ name STR:= if
         h HEAD-COLUMN-NAME @ true unloop exit
      then
   loop name false ;

\ The column of fence g that holds `at.col`, or `at.c<n>` for n not 0: the
\ closed head's own `vK` and 0 where it selects it, else its place in g's
\ columns, appended where it has none, its text copied from the work arena
\ only then.
: FENCE-PLACE ( ^plan ^kept-fence str str n -- str n )
   {: plan g:^ at:str col:str n:n :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan WORK-AL {: al:^ :}
   al at s" ." JOIN-IN$ {: dot:str :}
   n 0= if al dot col JOIN-IN$ else al  al dot s" c" JOIN-IN$  n FMT:INT$
   JOIN-IN$ then {: name:str :}
   g name HEAD-VAR if work mark ARENA:CUT 0 exit then drop
   g KEPT-FENCE-READS @ {: r:^ :}
   r name COLUMN-PLACE if work mark ARENA:CUT col swap exit then {: k:n :}
   plan TREE name COPY$ {: kept:str :}
   work mark ARENA:CUT
   col plan r kept k g KEPT-FENCE-OWN @ +READ-COLUMN ;

\ Where col of the row is read under the read alias, found by what holds the
\ row's alias: the read alias, col and 0; col's place in the row's rows read
\ where read is the row's alias; or past a closed fence, its alias and what
\ FENCE-PLACE answers there.
: COL-PLACE ( ^plan str str str nullable<kept-fence> -- str str n )
   {: plan row:str read:str col:str first :}
   plan first row READ-HOLDING MATCH read-holder
      none OF read col 0 ENDOF
      rows OF {: r:^ :}
         read col
         read row STR:= if plan r col READ-PLACE else 0 then
      ENDOF
      fence OF {: g:^ :}
         plan row read col g KEPT-FENCE-NEXT @ RECURSE {: at:str c:str n:n :}
         g KEPT-FENCE-ALIAS @ plan g at c n FENCE-PLACE
      ENDOF
   ;MATCH ;

\ The late join of the OPTIONAL's own `lookup` join under the alias.
: OWN-JOIN-OF ( ^plan str -- nullable<late-join> )
   {: plan alias:str :}
   plan PLAN-OWN-JOINS @ MATCH nullable
      none OF NULLABLE:NONE ENDOF
      some OF {: js:^ :}
         js VEC:COUNT 0 ?do
            js i VEC:AT {: e:^ :}
            e OWN-JOIN-ALIAS @ alias STR:= if
               e OWN-JOIN-LATE @ NULLABLE:SOME unloop exit
            then
         loop NULLABLE:NONE
      ENDOF
   ;MATCH ;

\ Appends `at.c`, or `at.c<n>` for n not 0.
: +AT-COL ( ^rel str str n -- )
   {: v:^ at:str c:str n:n :}
   v at +SQL v s" ." +SQL
   n 0= if v c +SQL else v s" c" +SQL v n +INT then ;

\ Appends +AT-COL's text for COL-PLACE's at, c and n of the row's alias,
\ exact whatever the store's spelling; col must live as long as the plan.
: +PLACED-COL ( ^plan ^rel str str str -- )
   {: plan v:^ row:str read:str col:str :}
   plan row read col plan PLAN-FENCES @ COL-PLACE {: at:str c:str n:n :}
   v at c n +AT-COL ;

\ Appends col under the alias as +PLACED-COL does, which v then needs where
\ the alias is an OPTIONAL's own join.
: +COL ( ^plan ^rel str str -- )
   {: plan v:^ alias:str col:str :}
   plan alias OWN-JOIN-OF MATCH nullable
      none OF ENDOF
      some OF v swap +JOIN-NEED ENDOF
   ;MATCH
   plan v alias alias col +PLACED-COL ;

: +KEY-COL ( ^plan ^rel ^key str -- )
   {: plan where:^ k:^ alias:str :}
   plan where alias k KEY-COL @ +COL ;

\ Appends `(SELECT a.c FROM F2 AS a WHERE a.c2 = <k's column under alias>)`:
\ c the slot's col of key k, c2 its `lookup`'s on, F2 its item or head name.
: +LOOKUP-SQL ( ^plan ^rel ^key str -- )
   {: plan v:^ k:^ alias:str :}
   v +SELECTS v s" (SELECT a." +SQL v k KEY-SLOT-COL @ +SQL
   v s"  FROM " +SQL k KEY-LOOKUP-HEAD @ {: h:n :}
   h 0< if v k KEY-FROM @ +TEXT else plan v h +HEAD then
   v s"  AS a WHERE a." +SQL v k KEY-ON @ +SQL
   v s"  = " +SQL plan v k alias +KEY-COL v s" )" +SQL ;

\ The alias, in the allocator, of key k's `lookup` join number n of its
\ part's under the alias: the alias, p or o, and n+1 past n = 0.
: JOIN-ALIAS ( ^ALLOC:allocator ^key str n -- str )
   {: al:^ k:^ alias:str idx:n :}
   al alias k KEY-PART @ 1 = if s" p" else s" o" then JOIN-IN$
   idx 0 > if al swap idx 1+ FMT:INT$ JOIN-IN$ then ;

\ How many joins of keys before join n are of its part.
: PART-INDEX ( ^VEC:vector<key-join> n -- n )
   {: keys:^ n:n :}
   keys n VEC:AT KEY-JOIN-KEY @ KEY-PART @ {: part:n :}
   0 n 0 ?do keys i VEC:AT KEY-JOIN-KEY @ KEY-PART @ part = if 1+ then loop ;

\ Whether at is the alias of a `lookup` join of keys on the row under the
\ alias, in the work arena.
: JOINED-AS? ( ^plan ^VEC:vector<key-join> str str -- bool )
   {: plan keys:^ alias:str at:str :}
   keys VEC:COUNT 0 ?do
      plan WORK-AL keys i VEC:AT KEY-JOIN-KEY @ alias keys i PART-INDEX
      JOIN-ALIAS at STR:= if true unloop exit then
   loop false ;

\ Whether a read past a closing head of a column of the row, or of a
\ `lookup` joined on it, qualifies it with at: by the newest fence holding
\ the row, else by the row's alias or the join's.
: ROW-READ-AT? ( ^plan ^subject-row str -- bool )
   {: plan row:^ at:str :}
   row SUBJECT-ROW-ALIAS @ {: a:str :}
   plan plan PLAN-FENCES @ a READ-HOLDING MATCH read-holder
      fence OF KEPT-FENCE-ALIAS @ at STR:= exit ENDOF
      rows OF drop ENDOF
      none OF ENDOF
   ;MATCH
   a at STR:= if true exit then
   row SUBJECT-ROW-KEYS @ MATCH nullable
      none OF false ENDOF
      some OF {: keys:^ :} plan keys a at JOINED-AS? ENDOF
   ;MATCH ;

\ The number of key k's join among its part's in keys, from 0, and its
\ entry, none where keys has no k.
: KEY-INDEX ( ^VEC:vector<key-join> ^key -- n nullable<key-join> )
   {: keys:^ k:^ :}
   0 keys VEC:COUNT 0 ?do
      keys i VEC:AT {: e:^ :} e KEY-JOIN-KEY @ {: x:^ :}
      x KEY-PART @ k KEY-PART @ = if
         x NULLABLE:SOME k NULLABLE:SOME KEY= if
            e NULLABLE:SOME unloop exit
         then 1+
      then
   loop NULLABLE:NONE ;

\ Late join k, from 1.
: LATE-OF ( ^VEC:vector<^late-join> n -- ^late-join )
   1- VEC:AT @ ;

\ Whether the late join's text has digest h and writes t's text.
: JOIN-TEXT= ( ^plan ^late-join n ^rel -- bool )
   {: plan j:^ h:n t:^ :}
   j LATE-JOIN-DIGEST @ h <> if false exit then
   plan PLAN-CURSORS @ j LATE-JOIN-TEXT @ t REL= ;

\ Past 4 late joins an index costs least, measured at 8 to 192 of them.
4 constant LATE-SCAN-MOST

\ The plan's late join of the join text t, made with t at its first ask.
: LATE-JOIN-OF ( ^plan ^rel -- ^late-join )
   {: plan t:^ :}
   plan PLAN-LATE-JOINS @ {: lates:^ :}
   plan t REL-HASH {: h:n :}
   plan PLAN-LATE-INDEX @ lates VEC:COUNT h
   [: lates swap LATE-OF plan swap h t JOIN-TEXT= ;] FIND-ENTRY {: at:n :}
   at 0<> if lates at LATE-OF exit then
   plan PLAN-STATEMENT @ t h NEW-LATE-JOIN {: lj:^ :}
   lj lates VEC:PUSH !
   lates VEC:COUNT LATE-SCAN-MOST > if
      plan PLAN-LATE-INDEX plan PLAN-STATEMENT @ TEXTS-AL @ lates VEC:COUNT h
      [: lates swap LATE-OF LATE-JOIN-DIGEST @ ;] INDEX-NEWEST
   then lj ;

\ Files in j under key e the late join of k's `lookup` aliased a, with `AND
\ a.c IS NOT NULL` where c is not empty, linked into j's FROM where it stands;
\ an empty FROM's is its item, its ON a WHERE test: the rows its reader keeps
\ have the value, so they are the LEFT JOIN's. Where j is keyed, the join is
\ `LEFT JOIN LATERAL (SELECT * FROM F2 AS a WHERE <ON's test> OFFSET 0) AS a
\ ON true`, a probe of F2 per row: PostgreSQL can merge-join a plain join's
\ F2, reading its rows up to the largest key, where a read by key needs a few.
\ Any other read joins F2 plainly, once, where a probe per row could cost one
\ for each of many rows.
: FILE-LOOKUP ( ^plan ^joins ^key str str ^key str -- ^late-join )
   {: plan j:^ k:^ alias:str a:str e:^ c:str :}
   j JOINS-FROM @ {: r:^ :}
   r RELATION-FROM @ {: from:^ :}
   from EMPTY? {: first:bool :}
   first 0= j JOINS-KEYED @ and {: probe:bool :}
   plan PLAN-STATEMENT @ NEW-REL {: t:^ :}
   first 0= if t s"  LEFT JOIN " +SQL true r RELATION-JOINED! then
   probe if t s" LATERAL (SELECT * FROM " +SQL then
   k KEY-LOOKUP-HEAD @ {: h:n :}
   h 0< if t k KEY-FROM @ +TEXT else plan t h +HEAD then
   t s"  AS " +SQL t a +SQL
   first if plan NEW-SQL
   else t probe if s"  WHERE " else s"  ON " then +SQL t then {: on:^ :}
   on a +SQL on s" ." +SQL on k KEY-ON @ +SQL on s"  = " +SQL
   plan on k alias +KEY-COL
   c STR:LEN 0<> if
      on s"  AND " +SQL on a +SQL on s" ." +SQL on c +SQL
      on s"  IS NOT NULL" +SQL
   then
   probe if t s"  OFFSET 0) AS " +SQL t a +SQL t s"  ON true" +SQL then
   plan t LATE-JOIN-OF {: lj:^ :}
   first if on lj +JOIN-NEED plan r RELATION-WHERE @ on +OWN-TEST then
   j JOINS-KEYS @ VEC:PUSH {: x:^ :} e x KEY-JOIN-KEY ! lj x KEY-JOIN-LATE !
   false x KEY-JOIN-HELD !
   from lj LATE-JOIN-SLOT @ NULLABLE:SOME END-OPEN lj ;

\ Key k's join number among its part's under j, from 0, its late join,
\ FILE-LOOKUP's under k at its first ask, and whether a closed head holds it.
: +LOOKUP-JOIN ( ^plan ^joins ^key str -- n ^late-join bool )
   {: plan j:^ k:^ alias:str :}
   j JOINS-KEYS @ k KEY-INDEX {: idx:n had :}
   had MATCH nullable
      none OF ENDOF
      some OF {: e:^ :} idx e KEY-JOIN-LATE @ e KEY-JOIN-HELD @ exit ENDOF
   ;MATCH
   plan WORK-AL k alias idx JOIN-ALIAS {: a:str :}
   idx plan j k alias a k s" " FILE-LOOKUP false ;

\ The alias, in the statement's allocator, of an OPTIONAL's own join of k's
\ `lookup` into j, FILE-LOOKUP's under e with value c.
: +OPTIONAL-LOOKUP ( ^plan ^joins ^key str ^key str -- str )
   {: plan j:^ k:^ alias:str e:^ c:str :}
   0 j JOINS-KEYS @ {: keys:^ :}
   keys VEC:COUNT 0 ?do
      keys i VEC:AT KEY-JOIN-KEY @ KEY-PART @ k KEY-PART @ = if 1+ then
   loop {: idx:n :}
   plan PLAN-STATEMENT @ TEXTS-AL @ {: al:^ :}
   al k alias idx JOIN-ALIAS {: a:str :}
   plan j k alias a e c FILE-LOOKUP {: lj:^ :}
   plan PLAN-OWN-JOINS @ MATCH nullable
      none OF
         al 0 [type] own-join VEC:NEW dup NULLABLE:SOME plan PLAN-OWN-JOINS !
      ENDOF
      some OF ENDOF
   ;MATCH VEC:PUSH {: x:^ :} a x OWN-JOIN-ALIAS ! lj x OWN-JOIN-LATE ! a ;

\ The slot key k's `lookup` presents for slot sl, and its key by the `on`, in
\ the statement's allocator: bindings copied out of a region share them.
: LOOKUP-SLOT ( ^plan ^slot ^key -- ^slot ^key )
   {: plan sl:^ k:^ :}
   plan PLAN-STATEMENT @ TEXTS-AL @ {: al:^ :}
   al [type] key ALLOC:NEW {: e:^ :}
   k BYTE-VIEW e BYTE-VIEW [type] key width>n BYTE-COPY
   k KEY-ON @ e KEY-COL !  s" " e KEY-FROM !  s" " e KEY-ON !
   0 e KEY-LOOKUP-HEAD !
   al [type] slot ALLOC:NEW {: p:^ :}
   sl SLOT-COL @ p SLOT-COL !  sl SLOT-SHAPE @ p SLOT-SHAPE !
   e NULLABLE:SOME p SLOT-KEY !  NULLABLE:NONE p SLOT-ONLY !
   NULLABLE:NONE p SLOT-PAIR !  false p SLOT-UNIQUE !
   false p SLOT-INDEXED !  false p SLOT-NOTNULL !
   sl SLOT-DIGEST @ p SLOT-DIGEST !  sl SLOT-FRAGMENTS @ p SLOT-FRAGMENTS !
   s" " p SLOT-PRESENT !
   NULLABLE:NONE p SLOT-CARRIES !  s" " p SLOT-GUARD !  s" " p SLOT-TEXT !
   p e ;

\ The key where it has a `lookup`.
: LOOKUP-OF ( nullable<key> -- nullable<key> )
   MATCH nullable
      none OF NULLABLE:NONE ENDOF
      some OF
         dup KEY-FROM @ STR:LEN 0= if drop NULLABLE:NONE else NULLABLE:SOME then
      ENDOF
   ;MATCH ;

\ Appends column c under the alias, else the `lookup` of k: through j's
\ join, which v then needs, read past the closed head that holds it, or by
\ +LOOKUP-SQL where j is NULL-PTR.
: +COLUMN-SQL ( ^plan ^rel str nullable<key> str ^joins -- )
   {: plan v:^ c:str k alias:str j:^ :}
   k MATCH nullable
      none OF plan v alias c +COL ENDOF
      some OF {: key:^ :}
         j NULL-PTR = if plan v key alias +LOOKUP-SQL exit then
         plan j key alias +LOOKUP-JOIN {: idx:n lj:^ held:bool :}
         v lj +JOIN-NEED
         plan WORK-AL key alias idx JOIN-ALIAS {: a:str :}
         held if plan v alias a c +PLACED-COL exit then
         v a +SQL v s" ." +SQL v c +SQL
      ENDOF
   ;MATCH ;

\ Appends the slot under the alias, its `guard` aside: its column, as
\ +COLUMN-SQL reads it through j, or its term's reference.
: +UNGUARDED-SQL ( ^plan ^rel ^slot str ^joins -- )
   {: plan v:^ sl:^ alias:str j:^ :}
   sl SLOT-TERM? if v sl SLOT-TEXT @ +TERM-LITERAL exit then
   plan v sl SLOT-COL @ sl SLOT-KEY @ LOOKUP-OF alias j +COLUMN-SQL ;

\ Appends `<guard> AND ` under the alias for a guarded `cols` entry,
\ nothing for another slot.
: +GUARD-AND ( ^plan ^rel ^slot str -- )
   {: plan v:^ sl:^ alias:str :}
   sl SLOT-GUARD @ {: g:str :}
   g STR:LEN 0= if exit then
   plan v alias g +COL v s"  AND " +SQL ;

\ Appends the slot's value under the alias: +UNGUARDED-SQL's, NULL in a
\ row where a guarded entry's guard is not true.
: +SLOT-SQL ( ^plan ^rel ^slot str ^joins -- )
   {: plan v:^ sl:^ alias:str j:^ :}
   sl SLOT-GUARD @ {: g:str :}
   g STR:LEN 0= if plan v sl alias j +UNGUARDED-SQL exit then
   v s" CASE WHEN " +SQL plan v alias g +COL v s"  THEN " +SQL
   plan v sl alias j +UNGUARDED-SQL v s"  END" +SQL ;

: RECORD-SLOT ( ^plan n n -- ^slot )
   {: plan r:n k:n :} plan r SOURCE@ k SOURCE-SLOT ;

: RECORD-SHAPE ( ^plan ^VEC:vector<n> n n -- n )
   {: plan recs:^ j:n k:n :}
   plan recs j VEC:AT @ k RECORD-SLOT SLOT-KIND drop ;

: PART-COUNT ( ^spread -- n ) SPREAD-PARTS @ VEC:COUNT ;

\ Whether a and b are one spread, or both none.
: SAME-SPREAD? ( nullable<spread> nullable<spread> -- bool )
   {: a b :}
   a MATCH nullable
      none OF b NULLABLE:SOME? 0= ENDOF
      some OF {: x:^ :}
         b MATCH nullable
            none OF false ENDOF
            some OF x = ENDOF
         ;MATCH
      ENDOF
   ;MATCH ;

: PART-AT ( ^spread n -- ^spread-part )
   swap SPREAD-PARTS @ swap VEC:AT ;

: LAST-PART ( ^spread -- ^spread-part ) dup PART-COUNT 1- PART-AT ;

\ Whether the spread ends in a term part, of shape GENERIC, which holds
\ the terms its other part's shape does not.
: TERM-PART? ( ^spread -- bool ) LAST-PART SPREAD-PART-SHAPE @ 0< ;

\ A read of each named column of the spread, where there is one, copies n bytes.
: SET-PART-COPIES ( n nullable<spread> -- )
   {: k:n s :}
   s MATCH nullable none OF exit ENDOF some OF ENDOF ;MATCH {: sp:^ :}
   sp PART-COUNT 0 ?do
      sp i PART-AT SPREAD-PART-SOURCE {: at:^ :}
      at @ MATCH part-source
         named OF drop k PART-SOURCE-NAMED at ! ENDOF
         guarded OF drop ENDOF
         written OF drop ENDOF
      ;MATCH
   loop ;

\ Appends the part's value, a named or guarded column's read under alias.
: +PART-UNDER ( ^plan ^rel ^spread-part str -- )
   {: plan v:^ p:^ alias:str :}
   p SPREAD-PART-SOURCE @ MATCH part-source
      named OF {: col:str copies:n :} plan v alias col +COL copies v +COPIES
      ENDOF
      guarded OF {: sl:^ :} plan v sl alias NULL-PTR +SLOT-SQL ENDOF
      written OF {: sql:^ :} v sql +REL ENDOF
   ;MATCH ;

\ The part's guarded slot.
: PART-SLOT ( ^spread-part -- nullable<slot> )
   SPREAD-PART-SOURCE @ MATCH part-source
      named OF 2drop NULLABLE:NONE ENDOF
      guarded OF NULLABLE:SOME ENDOF
      written OF drop NULLABLE:NONE ENDOF
   ;MATCH ;

\ Appends `<guard> AND ` for a guarded part, nothing for another.
: +PART-GUARD ( ^plan ^rel ^spread-part str -- )
   {: plan v:^ p:^ alias:str :}
   p PART-SLOT MATCH nullable
      none OF ENDOF
      some OF {: sl:^ :} plan v sl alias +GUARD-AND ENDOF
   ;MATCH ;

\ b's slot where it is a guarded slot.
: GUARD-SLOT ( ^binding -- nullable<slot> )
   BINDING-SLOT @ MATCH nullable
      none OF NULLABLE:NONE ENDOF
      some OF
         dup SLOT-GUARD @ STR:LEN 0= if drop NULLABLE:NONE
         else NULLABLE:SOME then
      ENDOF
   ;MATCH ;

\ Whether b's value is a guarded slot's.
: GUARDED? ( ^binding -- bool ) GUARD-SLOT NULLABLE:SOME? ;

\ Whether an index serves `=` on column o: one on the bare column, and `=`
\ reads it native and unguarded, not through a generic shape's `in` call.
: INDEX-SERVES? ( ^binding -- bool )
   {: o:^ :} o BINDING-SHAPE @ -1 > o GUARDED? 0= and o BINDING-INDEXED? and ;

\ b's slot's key, none for a guarded slot.
: BINDING-KEY@ ( ^binding -- nullable<key> )
   {: b:^ :} b GUARDED? if NULLABLE:NONE exit then
   b BINDING-SLOT @ MATCH nullable
      none OF NULLABLE:NONE ENDOF
      some OF SLOT-KEY @ ENDOF
   ;MATCH ;

\ Appends `(<guard> AND ` where b is GUARDED?, nothing for another.
: +OPEN-GUARD ( ^plan ^rel ^binding -- )
   {: plan v:^ b:^ :}
   b GUARD-SLOT MATCH nullable
      none OF ENDOF
      some OF {: sl:^ :}
         v s" (" +SQL plan v sl b BINDING-ALIAS @ +GUARD-AND
      ENDOF
   ;MATCH ;

\ Appends the `)` of +OPEN-GUARD.
: +CLOSE-GUARD ( ^rel ^binding -- )
   {: v:^ b:^ :} b GUARDED? if v s" )" +SQL then ;

\ Appends b's value, a guarded slot's as its bare column, which an index
\ finds: only inside +OPEN-GUARD, in a test that drops false and NULL alike.
: +BARE ( ^plan ^rel ^binding -- )
   {: plan v:^ b:^ :}
   b GUARD-SLOT MATCH nullable
      none OF v b +BINDING ENDOF
      some OF {: sl:^ :}
         plan v sl b BINDING-ALIAS @ NULL-PTR +UNGUARDED-SQL
      ENDOF
   ;MATCH ;

\ +CALL-OF of f and x, x as +BARE writes it.
: +APPLY-BARE ( ^plan ^rel str ^binding -- )
   {: plan v:^ f:str x:^ :}
   v f +OPEN-CALL plan v x +BARE v s" )" +SQL ;

\ +PART-UNDER, a guarded part as its bare column: only after +PART-GUARD.
: +BARE-PART ( ^plan ^rel ^spread-part str -- )
   {: plan v:^ p:^ alias:str :}
   p PART-SLOT MATCH nullable
      none OF plan v p alias +PART-UNDER ENDOF
      some OF {: sl:^ :} plan v sl alias NULL-PTR +UNGUARDED-SQL ENDOF
   ;MATCH ;

\ Column i of the spread: its shape and its SQL.
: SPREAD-PART ( ^plan ^spread n -- n ^rel )
   {: plan sp:^ i:n :} sp i PART-AT {: p:^ :}
   plan NEW-SQL {: v:^ :} plan v p sp SPREAD-ALIAS @ +PART-UNDER
   p SPREAD-PART-SHAPE @ v ;

\ SPREAD-PART with +BARE-PART's SQL.
: BARE-SPREAD-PART ( ^plan ^spread n -- n ^rel )
   {: plan sp:^ i:n :} sp i PART-AT {: p:^ :}
   plan NEW-SQL {: v:^ :} plan v p sp SPREAD-ALIAS @ +BARE-PART
   p SPREAD-PART-SHAPE @ v ;

\ The spread's columns whose number keep chooses, each written by put:
\ one alone, several in COALESCE, empty for none. keep is a pure test,
\ asked twice of each column.
: SPREAD-COLUMNS ( ^plan ^spread [ n -- bool ] [ ^rel ^spread-part -- ]
      -- ^rel )
   {: plan sp:^ keep put :}
   0 sp PART-COUNT 0 ?do i keep execute if 1+ then loop
   1 > {: several:bool :}
   plan NEW-SQL {: v:^ :}
   several if v s" COALESCE(" +SQL then
   0 sp PART-COUNT 0 ?do
      i keep execute if
         dup 0<> if v s" ," +SQL then 1+ v sp i PART-AT put execute
      then
   loop drop
   several if v s" )" +SQL then v ;

\ The spread's columns whose shape is one root with shape x.
: ROOT-COLUMNS ( ^plan n ^spread -- ^rel )
   {: plan x:n sp:^ :}
   plan sp
   [: sp swap PART-AT SPREAD-PART-SHAPE @ plan swap x ONE-ROOT? ;]
   [: plan -rot sp SPREAD-ALIAS @ +PART-UNDER ;] SPREAD-COLUMNS ;

\ Appends the part's term: its shape's output function of its SQL, a term
\ part's SQL itself.
: +PART-TERM ( ^plan ^rel ^spread-part str -- )
   {: plan v:^ p:^ alias:str :}
   p SPREAD-PART-SHAPE @ {: x:n :}
   x 0< if plan v p alias +PART-UNDER exit then
   v plan x SHAPE@ SHAPE-OUT @ +OPEN-CALL
   plan v p alias +PART-UNDER v s" )" +SQL ;

\ The terms of the spread's columns whose number q chooses.
: TERM-COLUMNS ( ^plan ^spread [ n -- bool ] -- ^rel )
   {: plan sp:^ q :}
   plan sp q [: plan -rot sp SPREAD-ALIAS @ +PART-TERM ;] SPREAD-COLUMNS ;

\ The syntax arena's allocator: what it answers outlasts every region of
\ the compile.
: SYNTAX-AL ( ^plan -- ^ALLOC:allocator )
   TREE SYNTAX-ARENA @ ARENA:ALLOCATOR ;

\ Part i's name `vK_i` of variable K's column, in the syntax arena.
\ FMT:INT$ holds one render at a time.
: PART-NAME$ ( ^plan n n -- str )
   {: plan var:n i:n :}
   i FMT:INT$ STR:LEN {: il:n :}
   var FMT:INT$ str> {: vt vl:n :}
   plan SYNTAX-AL vl il + 2 + ALLOC:BYTES {: out size:n :}
   [char] v out c!
   vt out 1+ vl BYTE-COPY
   [char] _ out vl + 1+ c!
   i FMT:INT$ str> drop out vl + 2 + il BYTE-COPY
   out size >str ;

\ sp's parts become, in place, variable var's columns vK_i of a derived
\ table under alias; their shapes stay.
: NAME-COLUMNS ( ^plan str n ^spread -- )
   {: plan alias:str var:n sp:^ :}
   sp PART-COUNT 0 ?do
      plan var i PART-NAME$ 0 PART-SOURCE-NAMED
      sp i PART-AT SPREAD-PART-SOURCE !
   loop
   alias sp SPREAD-ALIAS ! NULLABLE:NONE sp SPREAD-CHOSEN ! ;

\ The spread of sp's parts as columns vK_i of a derived table under alias,
\ in the syntax arena.
: COLUMN-SPREAD ( ^plan str n ^spread -- ^spread )
   {: plan alias:str var:n sp:^ :}
   plan SYNTAX-AL {: al:^ :}
   al sp PART-COUNT [type] spread-part VEC:NEW-N {: ps:^ :}
   sp PART-COUNT 0 ?do
      sp i PART-AT SPREAD-PART-SHAPE @ ps i VEC:AT SPREAD-PART-SHAPE !
   loop
   al [type] spread ALLOC:NEW {: c:^ :} ps c SPREAD-PARTS !
   plan alias var c NAME-COLUMNS c ;

\ A copy of the data keys, their vector and their key records in the
\ allocator.
: COPY-DATA ( ^ALLOC:allocator ^data-keys -- ^data-keys )
   {: al:^ d:^ :}
   d DATA-KEYS-KEYS @ {: ks:^ :}
   al ks [type] data-key COPY-VEC {: cs:^ :}
   cs VEC:COUNT 0 ?do
      cs i VEC:AT {: e:^ :}
      al [type] key ALLOC:NEW {: k:^ :}
      e DATA-KEY-KEY @ BYTE-VIEW k BYTE-VIEW [type] key width>n BYTE-COPY
      k e DATA-KEY-KEY !
   loop
   al [type] data-keys ALLOC:NEW {: c:^ :}
   d BYTE-VIEW c BYTE-VIEW [type] data-keys width>n BYTE-COPY
   cs c DATA-KEYS-KEYS ! c ;

\ A copy of the spread, its parts and its chosen record in the allocator,
\ each arm copied as COPY-BINDINGS copies a binding; the rels as they are.
: COPY-SPREAD ( ^ALLOC:allocator ^spread -- ^spread )
   {: al:^ sp:^ :}
   al sp SPREAD-PARTS @ [type] spread-part COPY-VEC {: ps:^ :}
   al [type] spread ALLOC:NEW {: c:^ :}
   sp SPREAD-ALIAS @ c SPREAD-ALIAS ! ps c SPREAD-PARTS !
   NULLABLE:NONE c SPREAD-CHOSEN !
   sp SPREAD-CHOSEN @ MATCH nullable
      none OF c exit ENDOF
      some OF ENDOF
   ;MATCH {: ch:^ :}
   ch CHOSEN-ARMS @ {: arms:^ :}
   al arms VEC:COUNT BINDINGS-IN {: copy:^ :}
   arms VEC:COUNT 0 ?do
      arms i VEC:AT copy COPY-BINDING copy LAST {: b:^ :}
      b BINDING-SPREAD @ MATCH nullable
         none OF ENDOF
         some OF al swap RECURSE NULLABLE:SOME b BINDING-SPREAD ! ENDOF
      ;MATCH
      b BINDING-DATA @ MATCH nullable
         none OF ENDOF
         some OF al swap COPY-DATA NULLABLE:SOME b BINDING-DATA ! ENDOF
      ;MATCH
   loop
   al [type] chosen ALLOC:NEW {: cc:^ :}
   ch CHOSEN-TEST @ cc CHOSEN-TEST ! copy cc CHOSEN-ARMS !
   cc NULLABLE:SOME c SPREAD-CHOSEN ! c ;

\ Appends y as native shape k's: typed where k keeps it, else k's input of y.
: +NATIVE-OF ( ^plan ^rel n ^binding -- )
   {: plan v:^ k:n y:^ :}
   plan v k y +OWN-TYPED? if exit then
   v plan k SHAPE@ SHAPE-IN @ y +CALL-OF ;

\ Appends ` AND d(x) = d(y)` for x's digest d, nothing for none.
: +DIGEST-OF ( ^plan ^rel ^binding ^binding -- )
   {: plan v:^ x:^ y:^ :}
   x BINDING-DIGEST @ {: d:str :}
   d STR:LEN 0= if exit then
   v s"  AND " +SQL plan v d x +APPLY-BARE v s"  = " +SQL
   v d +OPEN-CALL plan v x BINDING-SHAPE @ y +NATIVE-OF v s" )" +SQL ;

\ Whether x carries a digest and y the same.
: SAME-DIGEST? ( ^binding ^binding -- bool )
   {: x:^ y:^ :}
   x BINDING-DIGEST @ {: d:str :}
   d STR:LEN 0<> d y BINDING-DIGEST @ STR:= and ;

\ Appends ` AND d(x) = d(y)`, both as +BARE writes them, for the digest d
\ x and y share; nothing when they carry none or differ.
: +SAME-DIGEST ( ^plan ^rel ^binding ^binding -- )
   {: plan v:^ x:^ y:^ :}
   x y SAME-DIGEST? 0= if exit then
   x BINDING-DIGEST @ {: d:str :}
   v s"  AND " +SQL plan v d x +APPLY-BARE v s"  = " +SQL
   plan v d y +APPLY-BARE ;

\ The term in column k of the data block's row, whose list cells the
\ parser made as consecutive nodes in column order.
: ROW-CELL ( ^syntax n n -- n )
   {: state row:n k:n :}
   state row k + NODE-A@ ;

\ Whether q holds of each term but UNDEF in column k of the data block's
\ rows.
: ALL-CELLS? ( ^plan n n [ n -- bool ] -- bool )
   {: plan rows:n k:n q :}
   plan TREE {: state :}
   rows begin dup 0<> while
      {: list:n :}
      state state list NODE-A@ k ROW-CELL {: t:n :}
      state t NODE-K N-UNDEF <> if
         t q execute 0= if false exit then
      then
      state list NODE-B@
   repeat drop true ;

\ Whether shape x holds every term but UNDEF of the VALUES column.
: HOLDS-COLUMN? ( ^plan n ^data-keys -- bool )
   {: plan x:n d:^ :}
   plan d DATA-KEYS-ROWS @ d DATA-KEYS-COLUMN @
   [: plan swap NODE-KNOWN plan x rot HOLDS? ;] ALL-CELLS? ;

\ The VALUES column's key column of set k.
: SET-KEY ( ^data-keys n -- nullable<data-key> )
   {: d:^ k:n :}
   d DATA-KEYS-KEYS @ {: ks:^ :}
   ks VEC:COUNT 0 ?do
      ks i VEC:AT {: e:^ :}
      e DATA-KEY-KEY @ KEY-SET @ k = if e NULLABLE:SOME unloop exit then
   loop NULLABLE:NONE ;

\ y's key column in the set of key k, none unless y has its table's alias
\ and shape x holds each term: a plain literal shares an IRI's key name.
: DATA-KEY-IN ( ^plan n ^key ^binding -- nullable<data-key> )
   {: plan x:n k:^ y:^ :}
   y BINDING-ALIAS @ STR:LEN 0= if NULLABLE:NONE exit then
   y BINDING-DATA @ MATCH nullable
      none OF NULLABLE:NONE ENDOF
      some OF {: d:^ :}
         d k KEY-SET @ SET-KEY MATCH nullable
            none OF NULLABLE:NONE ENDOF
            some OF {: e:^ :}
               plan x d HOLDS-COLUMN?
               if e NULLABLE:SOME else NULLABLE:NONE then
            ENDOF
         ;MATCH
      ENDOF
   ;MATCH ;

: DATA-KEY-OF ( ^plan ^binding ^key ^binding -- nullable<data-key> )
   {: plan x:^ k:^ y:^ :}
   plan x BINDING-SHAPE @ k y DATA-KEY-IN ;

\ Whether x's key matches a key column of y's VALUES data, so SAME-SQL
\ writes their meeting as that key match.
: DATA-KEYS? ( ^plan ^binding ^binding -- bool )
   {: plan x:^ y:^ :}
   x BINDING-KEY@ MATCH nullable
      none OF false ENDOF
      some OF {: k:^ :} plan x k y DATA-KEY-OF NULLABLE:SOME? ENDOF
   ;MATCH ;

\ `x's key k's column = y's`, `= ANY(y's)` where y's holds arrays of keys.
: KEY-SAME ( ^plan ^binding ^key ^binding ^data-key -- ^rel )
   {: plan x:^ k:^ y:^ e:^ :}
   plan NEW-SQL {: v:^ :}
   e DATA-KEY-ONE @ {: one:bool :}
   plan v k x BINDING-ALIAS @ +KEY-COL
   v one if s"  = " else s"  = ANY(" then +SQL
   plan v e DATA-KEY-KEY @ y BINDING-ALIAS @ +KEY-COL
   one 0= if v s" )" +SQL then v ;

\ The index of the spread's one part of shape t's root, -1 for none or
\ several.
: LONE-ROOT ( ^plan n ^spread -- n )
   {: plan t:n sp:^ :}
   -1 sp PART-COUNT 0 ?do
      plan sp i PART-AT SPREAD-PART-SHAPE @ t ONE-ROOT? if
         0< if i else -1 unloop exit then
      then
   loop ;

\ The condition that native x equals spread sp: in its columns of x's
\ root, else by x's input function of its term part; the plan's `false`
\ for neither, holding no x.
: SPREAD-SAME ( ^plan ^binding ^spread -- ^rel )
   {: plan x:^ sp:^ :}
   x BINDING-SHAPE @ {: t:n :}
   sp SPREAD-ALIAS @ {: alias:str :}
   plan t sp LONE-ROOT {: k:n :}
   k -1 > if
      plan NEW-SQL {: v:^ :}
      sp k PART-AT {: p:^ :} p PART-SLOT NULLABLE:SOME? {: guarded:bool :}
      plan v x +OPEN-GUARD
      guarded if v s" (" +SQL plan v p alias +PART-GUARD then
      plan v x +BARE v s"  = " +SQL plan v p alias +BARE-PART
      guarded if v s" )" +SQL then v x +CLOSE-GUARD v exit
   then
   plan t sp ROOT-COLUMNS {: cs:^ :}
   cs EMPTY? 0= sp TERM-PART? or 0= if
      plan PLAN-FALSE @ CONDITION-SQL @ exit
   then
   plan NEW-SQL {: v:^ :}
   plan v x +OPEN-GUARD plan v x +BARE v s"  = " +SQL
   cs EMPTY? if
      v plan t SHAPE@ SHAPE-IN @ +OPEN-CALL
      plan v sp LAST-PART alias +PART-UNDER v s" )" +SQL
   else v cs +REL then
   v x +CLOSE-GUARD v ;

\ How SAME-SQL writes that two bindings hold one term, with what its writer
\ reads; x is the higher-ranked.
ENUM meet-case
   VARIANT none ;VARIANT
   VARIANT one ;VARIANT
   VARIANT keyed FIELD x ^binding FIELD k ^key FIELD y ^binding
      FIELD e ^data-key
   ;VARIANT
   VARIANT spreads FIELD x ^binding FIELD sp ^spread ;VARIANT
   VARIANT native FIELD x ^binding FIELD y ^binding ;VARIANT
   VARIANT plain FIELD x ^binding FIELD y ^binding ;VARIANT
;ENUM

: MEET-FORM ( ^plan ^binding ^binding -- meet-case )
   {: plan a:^ o:^ :}
   plan a o COMPATIBLE? 0= if MEET-CASE-NONE exit then
   plan PLAN-CURSORS @ a BINDING-SQL @ o BINDING-SQL @ REL=
   if MEET-CASE-ONE exit then
   a BINDING-SHAPE @ KNOWN = o BINDING-SHAPE @ KNOWN = and
   if MEET-CASE-ONE exit then
   a RANK o RANK < if o a else a o then {: x:^ y:^ :}
   x BINDING-KEY@ MATCH nullable
      none OF ENDOF
      some OF {: k:^ :}
         plan x k y DATA-KEY-OF MATCH nullable
            none OF ENDOF
            some OF {: e:^ :} x k y e MEET-CASE-KEYED exit ENDOF
         ;MATCH
      ENDOF
   ;MATCH
   x BINDING-SHAPE @ -1 > y BINDING-SHAPE @ 0< and 0= if
      x y MEET-CASE-PLAIN exit
   then
   y BINDING-SPREAD @ MATCH nullable
      none OF x y MEET-CASE-NATIVE ENDOF
      some OF {: sp:^ :} x sp MEET-CASE-SPREADS ENDOF
   ;MATCH ;

\ The condition that bindings a and o, higher-ranked first, hold one term:
\ the plan's empty rel if one, its `false` if none fits, which nothing
\ appends to; native meets generic by its root.
: SAME-SQL ( ^plan ^binding ^binding -- ^rel )
   {: plan a:^ o:^ :}
   plan a o MEET-FORM MATCH meet-case
      none OF plan PLAN-FALSE @ CONDITION-SQL @ ENDOF
      one OF plan PLAN-EMPTY @ ENDOF
      keyed OF {: x:^ k:^ y:^ e:^ :} plan x k y e KEY-SAME ENDOF
      spreads OF {: x:^ sp:^ :} plan x sp SPREAD-SAME ENDOF
      native OF {: x:^ y:^ :}
         plan NEW-SQL {: v:^ :}
         plan v x +OPEN-GUARD plan v x +BARE v s"  = " +SQL
         plan v x BINDING-SHAPE @ y +NATIVE-OF
         plan v x y +DIGEST-OF v x +CLOSE-GUARD v
      ENDOF
      plain OF {: x:^ y:^ :}
         plan NEW-SQL {: v:^ :}
         plan v x +OPEN-GUARD plan v y +OPEN-GUARD
         plan v x +BARE v s"  = " +SQL plan v y +BARE
         plan v x y +SAME-DIGEST
         v y +CLOSE-GUARD v x +CLOSE-GUARD v
      ENDOF
   ;MATCH ;

\ Whether SAME-SQL tests b's column by its digest where b meets o: by b's own
\ where b is the native side of a native meet, else by one b and o share.
: DIGEST-MET? ( ^plan ^binding ^binding -- bool )
   {: plan b:^ o:^ :}
   plan b o MEET-FORM MATCH meet-case
      none OF false ENDOF
      one OF false ENDOF
      keyed OF 2drop 2drop false ENDOF
      spreads OF 2drop false ENDOF
      native OF drop {: x:^ :} x b = x BINDING-DIGEST @ STR:LEN 0<> and ENDOF
      plain OF SAME-DIGEST? ENDOF
   ;MATCH ;

\ b becomes the constant's value, a binding outside any scope.
: SET-CONSTANT ( ^plan n ^binding -- )
   {: plan node:n b:^ :}
   b -1 KNOWN plan node TERM-ARG plan node TERM-TEXT SET-BINDING ;

: CONSTANT-VALUE ( ^plan n -- ^binding )
   {: plan node:n :}
   plan AL [type] binding ALLOC:NEW {: b:^ :} plan node b SET-CONSTANT b ;

: +NULL-OR ( ^rel ^binding -- )
   {: v:^ b:^ :}
   b BINDING-ALWAYS? if exit then
   v b +BINDING v s"  IS NULL OR " +SQL ;

\ Adds to where that s and o meet in eq, their SAME-SQL: one term, or a maybe
\ one NULL. Answers the `IS NULL OR` condition it adds, none for a strict `=`.
: +MEET-EQ ( ^plan ^binding ^binding ^clause ^rel -- nullable<rel> )
   {: plan s:^ o:^ where:^ eq:^ :}
   s BINDING-ALWAYS? o BINDING-ALWAYS? and if
      plan where eq s BINDING-SQL @ NULLABLE:SOME o BINDING-SQL @ NULLABLE:SOME
      +STRICT NULLABLE:NONE exit
   then
   plan NEW-SQL {: v:^ :}
   v s" (" +SQL v s +NULL-OR v o +NULL-OR v eq +REL v s" )" +SQL
   plan where v +CONDITION v NULLABLE:SOME ;

\ Adds to where that s and o meet: one term, or a maybe one NULL.
\ Answers whether that is a strict `=`, which drops a NULL of either.
: +MEETS ( ^plan ^binding ^binding ^clause -- bool )
   {: plan s:^ o:^ where:^ :}
   plan s o SAME-SQL {: eq:^ :}
   eq EMPTY? if false exit then
   plan s o where eq +MEET-EQ NULLABLE:SOME? 0= ;

\ Whether the scope binds maybe a variable the list binds always.
: GATED? ( ^plan ^VEC:vector<binding> ^VEC:vector<binding> -- bool )
   {: plan scope:^ list:^ :}
   list VEC:COUNT 0= if false exit then
   plan scope FINDER {: f :}
   list VEC:COUNT 0 ?do
      list i VEC:AT {: o:^ :}
      plan f scope o BINDING-VAR @ FIND-BY {: k:n :}
      k -1 > o BINDING-ALWAYS? and if
         scope k VEC:AT BINDING-ALWAYS? 0= if true unloop exit then
      then
   loop false ;

\ Whether eq, SAME-SQL of two bindings, is a test a FROM item can make.
: TESTABLE? ( ^plan ^rel -- bool )
   {: plan eq:^ :} eq EMPTY? 0= eq plan PLAN-FALSE @ CONDITION-SQL @ <> and ;

\ +MEETS of s and o, x the one of them from outside the sublink: adds its gate
\ to gates where x is maybe, the other always and a FROM item can test it.
: +GATE-MEETS ( ^plan ^binding ^binding ^clause ^binding
      ^VEC:vector<outer-gate> -- bool )
   {: plan s:^ o:^ where:^ x:^ gates:^ :}
   plan s o SAME-SQL {: eq:^ :}
   eq EMPTY? if false exit then
   plan s o where eq +MEET-EQ MATCH nullable
      none OF true exit ENDOF
      some OF ENDOF
   ;MATCH {: test:^ :}
   x s = if o else s then {: y:^ :}
   x BINDING-ALWAYS? 0= y BINDING-ALWAYS? and plan eq TESTABLE? and if
      gates VEC:PUSH {: g:^ :}
      x BINDING-SQL @ g OUTER-GATE-LEFT ! eq g OUTER-GATE-SAME !
      y BINDING-SQL @ g OUTER-GATE-RIGHT ! test g OUTER-GATE-TEST !
   then false ;

\ The meeting a FROM item that always binds o tests as a gate against the
\ scope's maybe s: none where no index serves o or `=` cannot test it.
: GATE-MEETING ( ^plan ^binding ^binding -- nullable<rel> )
   {: plan s:^ o:^ :}
   s BINDING-ALWAYS? o BINDING-ALWAYS? 0= or if NULLABLE:NONE exit then
   o INDEX-SERVES? 0= if NULLABLE:NONE exit then
   plan s o SAME-SQL {: eq:^ :}
   plan eq TESTABLE? if eq NULLABLE:SOME else NULLABLE:NONE then ;

\ The meeting by which a `rows` read whose slot binds o reads by the scope's
\ s: none unless s is always bound and by key, an index serves o and a FROM
\ item can test it.
: KEY-MEETING ( ^plan ^binding ^binding -- nullable<rel> )
   {: plan s:^ o:^ :}
   s BINDING-ALWAYS? s BINDING-BY-KEY? and 0= if NULLABLE:NONE exit then
   o INDEX-SERVES? 0= if NULLABLE:NONE exit then
   plan s o SAME-SQL {: eq:^ :}
   plan eq TESTABLE? if eq NULLABLE:SOME else NULLABLE:NONE then ;

\ Whether a FROM item that always binds o tests its meeting with the scope's
\ s: in strict where s is always bound, else as a gate where an index serves o.
: INSIDE ( ^plan ^binding ^binding ^clause ^VEC:vector<gate> -- bool )
   {: plan s:^ o:^ strict:^ gates:^ :}
   o BINDING-ALWAYS? 0= if false exit then
   s BINDING-ALWAYS? if
      plan s o SAME-SQL {: eq:^ :}
      plan eq TESTABLE? 0= if false exit then
      plan strict eq s BINDING-SQL @ NULLABLE:SOME o BINDING-SQL @ NULLABLE:SOME
      +STRICT true exit
   then
   plan s o GATE-MEETING MATCH nullable
      none OF false exit ENDOF
      some OF ENDOF
   ;MATCH {: eq:^ :}
   gates VEC:PUSH {: g:^ :}
   s BINDING-SQL @ g GATE-LEFT ! eq g GATE-SAME !
   o BINDING-SQL @ g GATE-RIGHT ! true ;

\ Appends the gate's condition in the branch n before its own: its meeting
\ in its own, that it is unbound in a later one, either in an earlier one.
: +GATE ( ^rel ^gate n -- )
   {: out:^ g:^ n:n :}
   n 0= if out g GATE-SAME @ +REL exit then
   n 0 > if out s" (" +SQL then
   out g GATE-LEFT @ +REL out s"  IS NULL" +SQL
   n 0 > if out s"  OR " +SQL out g GATE-SAME @ +REL out s" )" +SQL then ;

\ Appends branch n, from 0, of the item's rows that meet the gates, the last
\ with each meeting after the tests that none is bound.
: +GATE-BRANCH ( ^plan ^rel ^rel ^clause ^VEC:vector<gate> n -- )
   {: plan out:^ item:^ strict:^ gates:^ n:n :}
   out s" SELECT * FROM " +SQL out item +REL out s"  WHERE " +SQL
   strict CLAUSE-EMPTY? 0= if plan out strict +CLAUSE out s"  AND " +SQL then
   gates VEC:COUNT 0 ?do
      i 0<> if out s"  AND " +SQL then
      out gates i VEC:AT i n - +GATE
   loop
   n gates VEC:COUNT < if exit then
   gates VEC:COUNT 0 ?do out s"  AND " +SQL out gates i VEC:AT 1 +GATE loop ;

\ Records that the innermost EXISTS's body wrote a screen, and one whose
\ union does not meet the row where not meets.
: SCREEN-WRITTEN ( ^plan bool -- )
   {: plan meets:bool :}
   true plan PLAN-SCREENED !  meets 0= if true plan PLAN-UNMET ! then ;

\ Pushes a union's open screen record under the plan's owner; answers its
\ index.
: OPEN-SCREEN ( ^plan -- n )
   {: plan :}
   plan PLAN-SCREENS @ {: ss:^ :} ss VEC:PUSH {: s:^ :}
   NULLABLE:NONE s SCREEN-HEAD !  NULLABLE:NONE s SCREEN-TAIL !
   s" " s SCREEN-HEAD-TEXT !  s" " s SCREEN-TAIL-TEXT !
   plan PLAN-OWNER @ s SCREEN-OWNER !  0 s SCREEN-ARMS !
   FATE-OPEN s SCREEN-FATE !  false s SCREEN-MEETS !  false s SCREEN-READ !
   false s SCREEN-TRACED !  false s SCREEN-PROBED !  ss VEC:COUNT 1- ;

\ PostgreSQL keeps the table of bs whole: they read no union.
: KEPT-WHOLE ( ^VEC:vector<binding> -- )
   {: bs:^ :}
   bs VEC:COUNT 0 ?do 1 >U16 bs i VEC:AT BINDING-SCREEN ! loop ;

\ b reads a column of union record k; past the field's range, unknown.
: RECORD-COLUMN ( ^plan ^binding n -- )
   {: plan b:^ k:n :}
   k 2 + dup 65535 > if drop 0 then >U16 b BINDING-SCREEN !
   true plan PLAN-SCREENS @ k VEC:AT SCREEN-TRACED ! ;

: RECORD-COLUMNS ( ^plan ^VEC:vector<binding> n -- )
   {: plan bs:^ k:n :}
   bs VEC:COUNT 0 ?do plan bs i VEC:AT k RECORD-COLUMN loop ;

\ Links an empty lasting rel at r's end, which a fill gives text later.
: +SCREEN-SLOT ( ^plan ^rel -- nullable<rel> )
   {: plan r:^ :}
   plan PLAN-STATEMENT @ NEW-REL NULLABLE:SOME {: slot :}
   r slot END-OPEN slot ;

: FILL-SCREEN-SLOT ( nullable<rel> str -- )
   {: slot t:str :}
   slot MATCH nullable none OF ENDOF some OF t REFILL ENDOF ;MATCH ;

\ Gives s's linked slots its texts; a linked head is a screen written.
: WRITE-SCREEN ( ^plan ^screen -- )
   {: plan s:^ :}
   s SCREEN-HEAD @ NULLABLE:SOME? 0= if exit then
   s SCREEN-HEAD @ s SCREEN-HEAD-TEXT @ FILL-SCREEN-SLOT
   s SCREEN-TAIL @ s SCREEN-TAIL-TEXT @ FILL-SCREEN-SLOT
   plan s SCREEN-MEETS @ SCREEN-WRITTEN ;

\ Fills record k where it is open: its texts go into its slots, now and
\ when linked.
: FILL-SCREEN ( ^plan n -- )
   {: plan k:n :}
   plan PLAN-SCREENS @ k VEC:AT {: s:^ :}
   s SCREEN-FATE @ FATE-OPEN FATE-EQ 0= if exit then
   FATE-FILLED s SCREEN-FATE !  plan s WRITE-SCREEN ;

\ Records the texts of record k's slots, written at once where k is filled.
: SCREEN-TEXTS ( ^plan n str str -- )
   {: plan k:n head:str tail:str :}
   plan PLAN-SCREENS @ k VEC:AT {: s:^ :}
   head s SCREEN-HEAD-TEXT !  tail s SCREEN-TAIL-TEXT !
   s SCREEN-FATE @ FATE-FILLED FATE-EQ if plan s WRITE-SCREEN then ;

\ Whether a record up s's owner links, of index first or more, has two
\ arms or more.
: SCREENED-ABOVE? ( ^plan ^screen n -- bool )
   {: plan s:^ first:n :}
   plan PLAN-SCREENS @ {: ss:^ :}
   s SCREEN-OWNER @ begin dup first < 0= while
      ss swap VEC:AT dup SCREEN-ARMS @ 1 > if drop true exit then
      SCREEN-OWNER @
   repeat drop false ;

\ Whether a level of an EXISTS or MINUS body is on the plan's levels.
: IN-SUBPLAN? ( ^plan -- bool )
   {: plan :}
   plan PLAN-LEVELS @ {: ls:^ :}
   ls VEC:COUNT 0 ?do
      ls i VEC:AT LEVEL-KIND @ MATCH edge
         group OF false ENDOF
         minus OF true ENDOF
         exists OF true ENDOF
         semi OF true ENDOF
         steps OF false ENDOF
         select OF false ENDOF
      ;MATCH if true unloop exit then
   loop false ;

\ Of the open records first to before last, drops each a screened one holds and
\ fills those the reach takes; read takes too each whose columns nothing traced.
: FILL-OPEN ( ^plan n n reach -- )
   {: plan first:n last:n r:reach :}
   r REACH-NONE REACH-EQ if exit then
   r REACH-EVERY REACH-EQ {: every:bool :}
   r REACH-PROBED REACH-EQ {: probed:bool :}
   plan PLAN-SCREENS @ {: ss:^ :}
   last ss VEC:COUNT min first ?do
      ss i VEC:AT {: s:^ :}
      s SCREEN-FATE @ FATE-OPEN FATE-EQ if
         plan s first SCREENED-ABOVE? if FATE-DROPPED s SCREEN-FATE !
         else
            probed if s SCREEN-PROBED @
            else every s SCREEN-READ @ or s SCREEN-TRACED @ 0= or then
            if plan i FILL-SCREEN then
         then
      then
   loop ;

\ Marks the open records first to before last as probed per row.
: MARK-PROBED ( ^plan n n -- )
   {: plan first:n last:n :}
   plan PLAN-SCREENS @ {: ss:^ :}
   last ss VEC:COUNT min first ?do
      ss i VEC:AT {: s:^ :}
      s SCREEN-FATE @ FATE-OPEN FATE-EQ if true s SCREEN-PROBED ! then
   loop ;

\ FILL-OPEN, only in an EXISTS or MINUS body, where copied SubPlans multiply.
: SETTLE ( ^plan n n reach -- )
   {: plan first:n last:n r:reach :}
   plan IN-SUBPLAN? 0= if exit then
   plan first last r FILL-OPEN ;

\ How far c's SubPlan conditions reach: none where no condition holds a
\ SubPlan, every where one that does is not exact, else read.
: SUBPLAN-REACH ( ^clause -- reach )
   {: c:^ :}
   c CLAUSE-CONDITIONS @ {: cs:^ :}
   REACH-NONE
   cs VEC:COUNT 0 ?do
      cs i VEC:AT {: e:^ :}
      e CONDITION-SQL @ SUBPLAN? if
         e CONDITION-EXACT @ 0= if drop REACH-EVERY unloop exit then
         drop REACH-READ
      then
   loop ;

\ Settles the records opened since the running relation's FROM began by the
\ reach of r's WHERE, r being that relation.
: SETTLE-WHERE ( ^plan ^relation -- )
   {: plan r:^ :}
   plan plan PLAN-FROM-SCREEN @ plan PLAN-SCREENS @ VEC:COUNT
   r RELATION-WHERE @ SUBPLAN-REACH SETTLE ;

\ Opens a union's subquery at a head slot of record at, -1 opening one, that
\ takes the WITH once filled; meets ORs into the record's. Answers the record.
: +SCREEN ( ^plan ^rel n bool -- n )
   {: plan r:^ at:n meets:bool :}
   at 0< if plan OPEN-SCREEN else at then {: k:n :}
   plan PLAN-SCREENS @ k VEC:AT {: s:^ :}
   plan r +SCREEN-SLOT s SCREEN-HEAD !  NULLABLE:NONE s SCREEN-TAIL !
   s SCREEN-MEETS @ meets or s SCREEN-MEETS !
   plan k s" WITH t0 AS (SELECT 1) " s" " SCREEN-TEXTS k ;

\ Appends under alias item's rows strict holds of that meet the gates, and last:
\ the kept rows, which meet every outer value. Answers the union's record.
: +GATED ( ^plan ^rel ^rel ^rel str ^clause ^VEC:vector<gate> bool -- n )
   {: plan out:^ item:^ last:^ alias:str strict:^ gates:^ meets:bool :}
   out s" (" +SQL plan out -1 meets +SCREEN {: k:n :}
   gates VEC:COUNT 1+ 0 ?do
      i 0<> if out s"  UNION ALL " +SQL then
      plan out i gates VEC:COUNT < if item else last then
      strict gates i +GATE-BRANCH
   loop
   out s" ) AS " +SQL out alias +SQL k ;

\ The records whose test is a condition of c, each condition once, as gates
\ in record order; and per condition, the place+1 of the gate it writes, 0
\ for none. Both in the work arena.
: MET-GATES ( ^plan ^clause ^VEC:vector<outer-gate>
      -- ^VEC:vector<n> ^VEC:vector<gate> )
   {: plan c:^ recs:^ :}
   c CLAUSE-CONDITIONS @ VEC:COUNT {: k:n :}
   plan WORK-AL k [type] n VEC:NEW-N {: at:^ :}
   k 0 ?do 0 at i VEC:AT ! loop
   plan WORK-AL 0 [type] gate VEC:NEW {: gates:^ :}
   recs VEC:COUNT 0 ?do
      recs i VEC:AT {: o:^ :} o OUTER-GATE-TEST @ {: a:^ :}
      plan c a plan a REL-HASH CONDITION-ENTRY {: e:n :}
      e 0<> if at e 1- VEC:AT @ 0= if
         gates VEC:PUSH {: g:^ :}
         o OUTER-GATE-LEFT @ g GATE-LEFT ! o OUTER-GATE-SAME @ g GATE-SAME !
         o OUTER-GATE-RIGHT @ g GATE-RIGHT !
         gates VEC:COUNT at e 1- VEC:AT !
      then then
   loop at gates ;

\ Per gate, the place of the first gate whose left writes its left's text.
: GATE-LEADERS ( ^plan ^VEC:vector<gate> -- ^VEC:vector<n> )
   {: plan gates:^ :}
   gates VEC:COUNT {: k:n :}
   plan WORK-AL k [type] n VEC:NEW-N {: ls:^ :}
   k 0 ?do
      i {: p:n :} gates p VEC:AT GATE-LEFT @ {: a:^ :}
      p p 0 ?do
         dup p = if
            plan PLAN-CURSORS @ gates i VEC:AT GATE-LEFT @ a REL=
            if drop i then
         then
      loop ls p VEC:AT !
   loop ls ;

\ Whether piece p writes condition e, from 1: not a gate's whose leader is
\ before p.
: PIECE-WRITES? ( ^VEC:vector<n> ^VEC:vector<n> n n -- bool )
   {: at:^ leaders:^ e:n p:n :}
   at e 1- VEC:AT @ {: g:n :}
   g 0= if true exit then leaders g 1- VEC:AT @ p >= ;

\ The text piece p writes for condition e, from 1: none for a gate's whose
\ leader is before p, its meeting for one of p's, else its own.
: PIECE-SQL ( n ^clause ^VEC:vector<n> ^VEC:vector<gate> ^VEC:vector<n> n
      -- nullable<rel> )
   {: e:n c:^ at:^ gates:^ leaders:^ p:n :}
   at leaders e p PIECE-WRITES? 0= if NULLABLE:NONE exit then
   at e 1- VEC:AT @ {: g:n :}
   g 0<> if leaders g 1- VEC:AT @ p = else false then
   if gates g 1- VEC:AT GATE-SAME @ else c e CONDITION-OF CONDITION-SQL @ then
   NULLABLE:SOME ;

\ Whether the gate's same reads the column sql.
: GATE-READS? ( ^cursors ^rel ^gate -- bool )
   {: cs:^ sql:^ g:^ :}
   cs sql g GATE-LEFT @ REL= cs sql g GATE-RIGHT @ REL= or ;

\ Whether piece p writes the col's null test: not where the `=` of a gate
\ p leads reads the column, as that `=` drops its NULL.
: PIECE-NEED? ( ^plan ^col ^VEC:vector<gate> ^VEC:vector<n> n -- bool )
   {: plan n:^ gates:^ leaders:^ p:n :}
   n WRITES-NEED? 0= if false exit then
   plan PLAN-CURSORS @ {: cs:^ :} n COL-SQL @ {: sql:^ :}
   gates VEC:COUNT 0 ?do
      leaders i VEC:AT @ p = if
         cs sql gates i VEC:AT GATE-READS? if false unloop exit then
      then
   loop true ;

\ Appends ` WHERE ` and piece p's clause, a row's CASE in place, any other
\ condition as PIECE-SQL answers and each null test PIECE-NEED? keeps;
\ nothing if none.
: +PIECE-WHERE ( ^plan ^rel ^clause ^VEC:vector<n> ^VEC:vector<gate>
      ^VEC:vector<n> n -- )
   {: plan out:^ c:^ at:^ gates:^ leaders:^ p:n :}
   c CLAUSE-CONDITIONS @ VEC:COUNT {: k:n :}
   false c CLAUSE-COLS @ {: cs:^ :}
   cs VEC:COUNT 0 ?do
      plan cs i VEC:AT gates leaders p PIECE-NEED? or
   loop
   k 1+ 1 ?do at leaders i p PIECE-WRITES? or loop
   0= if exit then
   out s"  WHERE " +TEXT
   out c 1 [: c at gates leaders p PIECE-SQL ;]
   [: plan swap gates leaders p PIECE-NEED? ;] +CONDITIONS ;

\ Appends `(CASE`, ` WHEN left IS NOT NULL THEN ` and piece p for each gate
\ p that leads, ` ELSE ` and piece count, ` END)`.
: +GATE-CASE ( ^plan ^rel ^VEC:vector<gate> ^VEC:vector<n> [ n -- ] -- )
   {: plan out:^ gates:^ leaders:^ piece :}
   out s" (CASE" +SQL
   gates VEC:COUNT 0 ?do
      leaders i VEC:AT @ i = if
         out s"  WHEN " +SQL out gates i VEC:AT GATE-LEFT @ +REL
         out s"  IS NOT NULL THEN " +SQL i piece execute
      then
   loop
   out s"  ELSE " +SQL gates VEC:COUNT piece execute out s"  END)" +SQL ;

\ s takes o's sql and what describes it.
: TAKE ( ^binding ^binding -- )
   {: s:^ o:^ :}
   o BINDING-SHAPE @ s BINDING-SHAPE !
   o BINDING-SQL @ s BINDING-SQL !
   \ s keeps its always bit and takes every other flag, so a
   \ flag added later is taken too.
   o BINDING-FLAGS @ 1 invert and
   s BINDING-FLAGS @ 1 and or >U16 s BINDING-FLAGS !
   o BINDING-SCREEN @ >U16 s BINDING-SCREEN !
   o BINDING-SPREAD @ s BINDING-SPREAD !
   o BINDING-TERM @ s BINDING-TERM !
   o BINDING-SLOT @ s BINDING-SLOT ! o BINDING-ALIAS @ s BINDING-ALIAS !
   o BINDING-DIGEST @ s BINDING-DIGEST ! o BINDING-DATA @ s BINDING-DATA !
   o BINDING-FRAGMENTS @ s BINDING-FRAGMENTS ! ;

\ b reads sql, no column, which its spread and slot do not describe; kept:
\ sql reads b's column through a derived table: its digest and fragments
\ hold, and its index unless that is a materialized CTE, which no `=` enters.
: SET-SQL ( ^rel ^binding bool -- )
   {: sql:^ b:^ kept:bool :}
   sql b BINDING-SQL ! false b BINDING-MERGED! false b BINDING-PAIR!
   false b BINDING-COLUMN! false b BINDING-LITERAL! false b BINDING-WITNESSED!
   false b BINDING-RAISES! 0 >U16 b BINDING-SCREEN !
   kept 0= if false b BINDING-INDEXED! false b BINDING-BY-KEY! then
   NULLABLE:NONE b BINDING-SPREAD ! b kept UNKEYED ;

\ Appends part i of variable K's column of a derived table under alias, as a
\ term: `alias.vK_i`, through the output function of its shape x.
: +PART-READ ( ^plan ^rel str n n n -- )
   {: plan v:^ alias:str var:n i:n x:n :}
   x 0< 0= if v plan x SHAPE@ SHAPE-OUT @ +OPEN-CALL then
   v alias +SQL v s" ." +SQL v var i +PART-NAME
   x 0< 0= if v s" )" +SQL then ;

\ Appends b's variable's column of a derived table under alias: `alias.vK`,
\ or its spread's parts as one term, their COALESCE.
: +COLUMN-READ ( ^plan ^rel str ^binding -- )
   {: plan v:^ alias:str b:^ :}
   b BINDING-VAR @ {: var:n :} b BINDING-SPREAD @ MATCH nullable
      none OF v alias var +NAME-OF exit ENDOF
      some OF ENDOF
   ;MATCH {: sp:^ :}
   sp PART-COUNT 1 > {: several:bool :}
   several if v s" COALESCE(" +SQL then
   sp PART-COUNT 0 ?do
      i 0<> if v s" ," +SQL then
      plan v alias var i sp i PART-AT SPREAD-PART-SHAPE @ +PART-READ
   loop
   several if v s" )" +SQL then ;

\ b reads its variable's column of a derived table under alias by value
\ alone: a leaf, its digest and fragments kept where b had no spread, and
\ it has none now.
: VALUE-READ ( ^plan ^binding str -- )
   {: plan b:^ alias:str :}
   plan PLAN-LEAVES @ NEW-REL {: v:^ :}
   plan v alias b +COLUMN-READ
   v b b BINDING-SPREAD @ NULLABLE:SOME? 0= SET-SQL ;

\ VALUE-READ, b's spread now its parts' columns `alias.vK_i`, in place where
\ b owns it, else a copy; b's index serves them except through a CTE.
: COLUMN-READ ( ^plan ^binding str bool -- )
   {: plan b:^ alias:str own:bool :}
   b BINDING-SPREAD @ {: s :} b BINDING-INDEXED? {: ix:bool :}
   plan b alias VALUE-READ true b BINDING-COLUMN! ix b BINDING-INDEXED!
   s MATCH nullable none OF exit ENDOF some OF ENDOF ;MATCH {: sp:^ :}
   GENERIC b BINDING-SHAPE ! s" " b BINDING-TERM !
   own if plan alias b BINDING-VAR @ sp NAME-COLUMNS s else
      plan alias b BINDING-VAR @ sp COLUMN-SPREAD NULLABLE:SOME
   then b BINDING-SPREAD ! ;

\ Before an item that would write b, r's binding, more than once, in a gate's
\ branches or a triple's arms: where b is a value no column holds and that
\ cannot raise, r's FROM gains the stand `CROSS JOIN LATERAL (SELECT value AS
\ vK OFFSET 0) AS tK` and b reads tK.vK, so each row evaluates the value once.
: +VALUE-STAND ( ^plan ^relation ^binding -- )
   {: plan r:^ b:^ :}
   b BINDING-COLUMN? b BINDING-LITERAL? or b BINDING-WITNESSED? or
   b BINDING-RAISES? or if exit then
   b BINDING-SHAPE @ KNOWN = if exit then
   b BINDING-SPREAD @ NULLABLE:SOME? if exit then
   r RELATION-FROM @ {: from:^ :}
   from EMPTY? if exit then
   plan NEW-SQL {: t:^ :}
   t s" (SELECT " +SQL t b +BINDING t s"  AS " +SQL t b BINDING-VAR @ +NAME
   t s"  OFFSET 0)" +SQL
   plan NEXT-ALIAS {: alias:str :}
   r s"  CROSS JOIN LATERAL " +JOIN 1 r +TABLES
   from t +REL from s"  AS " +TEXT from alias +TEXT
   plan b alias false COLUMN-READ  0 b BINDING-SQL @ REL-COPIES! ;

\ Appends b's value, or each part's of its spread, `,` between two.
: +PART-VALUES ( ^plan ^rel ^binding -- )
   {: plan v:^ b:^ :}
   b BINDING-SPREAD @ MATCH nullable
      none OF v b +BINDING exit ENDOF
      some OF ENDOF
   ;MATCH {: sp:^ :}
   sp PART-COUNT 0 ?do
      i 0<> if v s" ," +SQL then
      plan v sp i PART-AT sp SPREAD-ALIAS @ +PART-UNDER
   loop ;

\ s becomes the first bound of maybe bindings s and o: native where their
\ shapes share a root, of the root where they differ, else a term.
: COALESCED ( ^plan ^binding ^binding -- )
   {: plan s:^ o:^ :}
   s BINDING-SHAPE @ {: x:n :} o BINDING-SHAPE @ {: y:n :}
   plan NEW-SQL {: v:^ :}
   v s" COALESCE(" +SQL
   plan x y ONE-ROOT? if
      v s +BINDING v s" ," +SQL v o +BINDING
      plan x y UNITED s BINDING-SHAPE !
   else
      plan v s +TERM v s" ," +SQL plan v o +TERM
      GENERIC s BINDING-SHAPE !
   then
   s BINDING-MERGED? s BINDING-PAIR? or o BINDING-MERGED? or
   o BINDING-PAIR? or 0= s BINDING-SHAPE @ -1 > and {: pair:bool :}
   s BINDING-RAISES? o BINDING-RAISES? or {: raises:bool :}
   s" " s BINDING-TERM ! v s" )" +SQL v s false SET-SQL
   raises s BINDING-RAISES!
   pair s BINDING-PAIR! pair 0= s BINDING-MERGED! ;

\ s becomes its variable's value once o joins it, maybe under an OPTIONAL; an
\ always bound s takes a sure o ranking higher, or a narrower native shape,
\ but not one its VALUES data keys: a later reader the data keys meets s too.
: MERGE ( ^plan ^binding ^binding bool -- )
   {: plan s:^ o:^ optional:bool :}
   o BINDING-ALWAYS? optional 0= and {: sure:bool :}
   s BINDING-ALWAYS? if
      sure 0= if exit then
      o BINDING-SHAPE @ s BINDING-SHAPE @ {: x:n y:n :}
      x y = if exit then
      plan o s DATA-KEYS? if exit then
      o RANK s RANK > if s o TAKE exit then
      x -1 > if plan x y WITHIN? if x s BINDING-SHAPE ! then then exit
   then
   sure if s o TAKE true s BINDING-ALWAYS! exit then
   plan s o COALESCED ;

\ A copy of b in the plan's allocator, COALESCED with o.
: COALESCED-COPY ( ^plan ^binding ^binding -- ^binding )
   {: plan b:^ o:^ :}
   plan 1 NEW-BINDINGS {: m:^ :}
   b m COPY-BINDING m LAST {: s:^ :}
   plan s o COALESCED s ;

\ The digest of a merge's key: its variable and its operands' sql and shape.
: MERGE-DIGEST ( n ^rel n ^rel n -- n )
   {: var:n left:^ ls:n right:^ rs:n :}
   left PTR>N HM:HASH64 right PTR>N xor
   var 40 lshift xor ls 20 lshift xor rs xor HM:HASH64 ;

\ The digest of merge k of ms, from 1.
: ENTRY-DIGEST ( ^VEC:vector<merged> n -- n )
   1- VEC:AT {: e:^ :}
   e MERGED-VAR @ e MERGED-LEFT @ e MERGED-LEFT-SHAPE @
   e MERGED-RIGHT @ e MERGED-RIGHT-SHAPE @ MERGE-DIGEST ;

\ Whether e is the merge of b with o.
: MERGE-OF? ( ^merged ^binding ^binding -- bool )
   {: e:^ b:^ o:^ :}
   e MERGED-VAR @ b BINDING-VAR @ =
   e MERGED-LEFT @ b BINDING-SQL @ = and
   e MERGED-LEFT-SHAPE @ b BINDING-SHAPE @ = and
   e MERGED-RIGHT @ o BINDING-SQL @ = and
   e MERGED-RIGHT-SHAPE @ o BINDING-SHAPE @ = and ;

\ Past 4 merges an index costs least, measured at 8 to 96 of them.
4 constant MERGE-SCAN-MOST

\ Keeps the plan's first n merges: no index where it keeps MERGE-SCAN-MOST
\ or fewer, else the dropped ones' slots emptied newest first, as if never
\ indexed.
: CUT-MERGES ( ^plan n -- )
   {: plan n:n :}
   plan PLAN-MERGES @ {: ms:^ :} plan PLAN-MERGE-INDEX {: cell:^ :}
   cell @ MATCH nullable
      none OF ENDOF
      some OF {: x:^ :}
         n MERGE-SCAN-MOST <= if
            x VEC:DELETE NULLABLE:NONE cell !
         else
            ms VEC:COUNT begin dup n > while {: k:n :}
               x ms k ENTRY-DIGEST FIRST-SLOT
               begin x over VEC:AT @ k <> while x swap NEXT-SLOT repeat
               0 >U32 x rot VEC:AT !  k 1-
            repeat drop
         then
      ENDOF
   ;MATCH
   ms n VEC:RESIZE-N ;

\ COALESCED-COPY of maybe bindings b and o, made once in the statement
\ where neither operand's rel is in scratch texts, and that merge's number
\ from 1; 0 for a copy made each time.
: COALESCED-PAIR ( ^plan ^binding ^binding -- ^binding n )
   {: plan b:^ o:^ :}
   b BINDING-SQL @ STAYS? o BINDING-SQL @ STAYS? and 0= if
      plan b o COALESCED-COPY 0 exit
   then
   plan PLAN-MERGES @ {: ms:^ :}
   b BINDING-VAR @ b BINDING-SQL @ b BINDING-SHAPE @
   o BINDING-SQL @ o BINDING-SHAPE @ MERGE-DIGEST {: h:n :}
   plan PLAN-MERGE-INDEX @ ms VEC:COUNT h
   [: ms swap 1- VEC:AT b o MERGE-OF? ;] FIND-ENTRY {: k:n :}
   k 0<> if ms k 1- VEC:AT MERGED-BINDING @ k exit then
   ms VEC:PUSH {: e:^ :}
   b BINDING-VAR @ e MERGED-VAR !
   b BINDING-SQL @ e MERGED-LEFT ! b BINDING-SHAPE @ e MERGED-LEFT-SHAPE !
   o BINDING-SQL @ e MERGED-RIGHT ! o BINDING-SHAPE @ e MERGED-RIGHT-SHAPE !
   ms VEC:COUNT MERGE-SCAN-MOST > if
      plan PLAN-MERGE-INDEX ms VEC:ALLOCATOR ms VEC:COUNT h
      [: ms swap ENTRY-DIGEST ;] INDEX-NEWEST
   then
   plan [: plan b o COALESCED-COPY e MERGED-BINDING ! ;] IN-STATEMENT
   e MERGED-BINDING @ ms VEC:COUNT ;

\ b's variable's binding once o joins it: o where MERGE takes o, b where b
\ stays, though MERGE may narrow its shape, else COALESCED-PAIR's if merges;
\ and COALESCED-PAIR's number where it pairs, else 0.
: JOINED ( ^plan ^binding ^binding bool -- ^binding n )
   {: plan b:^ o:^ merges:bool :}
   o BINDING-ALWAYS? if
      b BINDING-ALWAYS? 0= if o 0 exit then
      o RANK b RANK >  plan o b DATA-KEYS? 0=  and
      if o else b then 0 exit
   then
   b BINDING-ALWAYS? merges 0= or if b 0 exit then
   plan b o COALESCED-PAIR ;

\ Variable n's binding in a layer whose bs bind it first at k, not from end
\ on, b the under's: bs's k-th where b is none, else b JOINED with each.
: LAYER-BINDING ( ^plan nullable<binding> ^VEC:vector<binding> n n n bool
      -- ^binding )
   {: plan b bs:^ k:n end:n var:n merges:bool :}
   b MATCH nullable
      none OF bs k VEC:AT ENDOF
      some OF
         end k ?do
            bs i VEC:AT {: o:^ :}
            o BINDING-VAR @ var = if plan swap o merges JOINED drop then
         loop
      ENDOF
   ;MATCH ;

\ Whether merge e of the plan, from 1, is still j; 0 is none. Cuts drop
\ from the top, so all the merges under a standing one stand.
: MERGE-STANDS? ( ^plan n nullable<binding> -- bool )
   {: plan e:n j :}
   e 0= if true exit then
   plan PLAN-MERGES @ {: ms:^ :}
   e ms VEC:COUNT > if false exit then
   ms e 1- VEC:AT MERGED-BINDING @ NULLABLE:SOME j = ;

\ Binder x's kept fold with or without merges and the merge it rests on;
\ none where unasked or where a cut dropped that merge.
: KEPT-FOLD ( ^plan ^binder bool -- nullable<binding> n )
   {: plan x:^ merges:bool :}
   merges 0= if x BINDER-CHOSEN @ 0 exit then
   x BINDER-JOINED @ x BINDER-ENTRY @ {: j e:n :}
   plan e j MERGE-STANDS? if j e else NULLABLE:NONE 0 then ;

\ Keeps r as binder x's fold with or without merges, resting on merge e;
\ e -1, a copy made each time, keeps none.
: KEEP-FOLD ( ^binder ^binding n bool -- )
   {: x:^ r:^ e:n merges:bool :}
   merges 0= if r NULLABLE:SOME x BINDER-CHOSEN ! exit then
   e 0< if NULLABLE:NONE else r NULLABLE:SOME then x BINDER-JOINED !
   e 0 max >U32 x BINDER-ENTRY ! ;

\ The merge r rests on, JOINED from b, resting on merge e, with o: e where
\ r is b, 0 where o, n where JOINED paired them, -1 for a copy.
: FOLD-ENTRY ( ^binding n ^binding ^binding n -- n )
   {: b:^ e:n o:^ r:^ n:n :}
   r b = if e exit then
   r o = if 0 exit then
   n 0= if -1 else n then ;

\ Binder n's binding JOINED onto those of the visible binders under it,
\ lowest first, as LAYER-BINDING joins a layer's onto its under's, kept on
\ the binder; and the merge it rests on, as KEEP-FOLD takes it.
: BINDER-BINDING ( ^plan ^substitution n bool -- ^binding n )
   {: plan s:^ t:n merges:bool :}
   s SUBSTITUTION-BINDERS @ t 1- VEC:AT {: x:^ :}
   plan x merges KEPT-FOLD {: m k:n :}
   m MATCH nullable none OF ENDOF some OF k exit ENDOF ;MATCH
   x BINDER-BOUND @ {: o:^ :} x BINDER-BELOW @ {: d:n :}
   d s SUBSTITUTION-BASE @ > if
      plan s d merges RECURSE {: b:^ e:n :}
      plan b o merges JOINED {: j:^ n:n :}
      j b e o j n FOLD-ENTRY
   else o 0 then {: r:^ re:n :}
   x r re merges KEEP-FOLD  r re ;

\ SCOPE-BINDING of variable n in the substitution, through its binders.
: OUTER-BINDING ( ^plan n bool -- nullable<binding> )
   {: plan var:n merges:bool :}
   plan PLAN-SUBSTITUTION @ MATCH nullable
      none OF NULLABLE:NONE ENDOF
      some OF {: s:^ :}
         s SUBSTITUTION-TOPS @ {: tops:^ :}
         var tops VEC:COUNT < if tops var VEC:AT @ else 0 then {: t:n :}
         t s SUBSTITUTION-BASE @ > if
            plan s t merges BINDER-BINDING drop NULLABLE:SOME
         else NULLABLE:NONE then
      ENDOF
   ;MATCH ;

\ Variable n's binding in the scope, none where no layer binds it: the first
\ layer binding it gives LAYER-BINDING's, the substitution OUTER-BINDING's.
: SCOPE-BINDING ( ^plan nullable<layer> n bool -- nullable<binding> )
   {: plan scope var:n merges:bool :}
   scope begin
      MATCH nullable
         none OF NULLABLE:NONE false ENDOF
         some OF {: l:^ :}
            l NULLABLE:SOME plan PLAN-OUTER @ = if
               plan var merges OUTER-BINDING exit
            then
            l LAYER-BINDINGS @ {: bs:^ :}
            plan bs var FIND-SPAN {: k:n end:n :}
            k -1 > if
               plan plan l LAYER-UNDER @ var merges RECURSE bs k end var
               merges LAYER-BINDING NULLABLE:SOME exit
            then
            l LAYER-UNDER @ true
         ENDOF
      ;MATCH
   while repeat drop NULLABLE:NONE ;

: LOOKUP ( ^plan nullable<layer> n -- nullable<binding> ) true SCOPE-BINDING ;

\ LOOKUP's answer, but the lower of two maybe bindings where LOOKUP would
\ merge them: none and BINDING-ALWAYS? as LOOKUP's, with no merge built.
: BOUND-IN ( ^plan nullable<layer> n -- nullable<binding> )
   false SCOPE-BINDING ;

\ Where the innermost EXISTS's substitution binds var, marks the owner's
\ record and each above it in that EXISTS's body as meeting the row.
: MARK-MEETS ( ^plan n -- )
   {: plan var:n :}
   plan plan PLAN-PUSHED @ var BOUND-IN NULLABLE:SOME? 0= if exit then
   plan PLAN-OWNER @ begin dup plan PLAN-FIRST-SCREEN @ < 0= while
      plan PLAN-SCREENS @ swap VEC:AT
      true over SCREEN-MEETS !  SCREEN-OWNER @
   repeat drop ;

\ Pushes scope's layers down to stop, lowest first; a variable's lowest
\ layer gives only its first binding there, a later one only its always.
: +LAYERS ( ^plan nullable<layer> nullable<layer> -- )
   {: plan scope stop :}
   scope stop = if exit then
   scope MATCH nullable
      none OF ENDOF
      some OF {: l:^ :}
         plan l LAYER-UNDER @ stop RECURSE
         l LAYER-BINDINGS @ {: bs:^ :}
         bs VEC:COUNT 0= if exit then
         plan PLAN-SUBSTITUTION @ MATCH nullable
            none OF
               plan OWN-REGION {: rg:^ :} rg REGION-ALLOCATOR {: al:^ :}
               al [type] substitution ALLOC:NEW {: s:^ :}
               rg s SUBSTITUTION-REGION !
               al 0 [type] binder VEC:NEW s SUBSTITUTION-BINDERS !
               al plan PLAN-VARIABLES @ VEC:COUNT [type] u32 VEC:NEW-N
               s SUBSTITUTION-TOPS !  0 s SUBSTITUTION-BASE !
               s NULLABLE:SOME plan PLAN-SUBSTITUTION ! s
            ENDOF
            some OF ENDOF
         ;MATCH {: s:^ :}
         s SUBSTITUTION-BINDERS @ {: xs:^ :} s SUBSTITUTION-TOPS @ {: tops:^ :}
         s SUBSTITUTION-BASE @ {: base:n :} xs VEC:COUNT {: start:n :}
         bs VEC:COUNT 0 ?do
            bs i VEC:AT {: o:^ :} o BINDING-VAR @ {: v:n :}
            v tops VEC:COUNT >= if tops v 1+ VEC:RESIZE-N then
            tops v VEC:AT {: top:^ :} top @ {: t:n :}
            t base > {: seen:bool :}
            seen if xs t 1- VEC:AT BINDER-ALWAYS @ else false then
            o BINDING-ALWAYS? or {: always:bool :}
            seen t start > and if xs t 1- VEC:AT BINDER-BELOW @ base <=
            else false then
            if always xs t 1- VEC:AT BINDER-ALWAYS !
            else
               xs VEC:PUSH {: x:^ :}
               o x BINDER-BOUND ! t >U32 x BINDER-BELOW !
               NULLABLE:NONE x BINDER-JOINED !
               NULLABLE:NONE x BINDER-CHOSEN ! 0 >U32 x BINDER-ENTRY !
               always x BINDER-ALWAYS !
               xs VEC:COUNT >U32 top !
            then
         loop
      ENDOF
   ;MATCH ;

\ Makes scope the substitution, answering POP-OUTER's mark and base: a
\ scope over it adds its layer; another hides every binder, adds its chain.
: PUSH-OUTER ( ^plan nullable<layer> -- n n )
   {: plan scope :}
   plan PLAN-OUTER @ {: outer :}
   plan PLAN-SUBSTITUTION @ MATCH nullable
      none OF 0 0 ENDOF
      some OF {: s:^ :}
         s SUBSTITUTION-BINDERS @ VEC:COUNT s SUBSTITUTION-BASE @
      ENDOF
   ;MATCH {: mark:n base:n :}
   scope MATCH nullable
      none OF false ENDOF
      some OF LAYER-UNDER @ outer = ENDOF
   ;MATCH {: stacked:bool :}
   stacked 0= if
      plan PLAN-SUBSTITUTION @ MATCH nullable
         none OF ENDOF
         some OF mark swap SUBSTITUTION-BASE ! ENDOF
      ;MATCH
   then
   plan scope stacked if outer else NULLABLE:NONE then +LAYERS
   scope plan PLAN-OUTER !  mark base ;

\ Makes outer the substitution again, mark and base PUSH-OUTER's answer.
: POP-OUTER ( ^plan nullable<layer> n n -- )
   {: plan outer mark:n base:n :}
   outer plan PLAN-OUTER !
   plan PLAN-SUBSTITUTION @ MATCH nullable
      none OF exit ENDOF
      some OF ENDOF
   ;MATCH {: s:^ :}
   mark 0= if
      s SUBSTITUTION-REGION @ END-REGION
      NULLABLE:NONE plan PLAN-SUBSTITUTION ! exit
   then
   s SUBSTITUTION-BINDERS @ {: xs:^ :} s SUBSTITUTION-TOPS @ {: tops:^ :}
   xs VEC:COUNT {: count:n :}
   count mark - 0 ?do
      xs count 1- i - VEC:AT {: x:^ :}
      x BINDER-BELOW @ tops x BINDER-BOUND @ BINDING-VAR @ VEC:AT !
   loop
   xs mark VEC:RESIZE-N  base s SUBSTITUTION-BASE ! ;

\ Whether the substitution binds variable n on every row, as when pushed:
\ SPARQL 18.6 makes it a constant of the group, not one of its variables.
: SUBSTITUTED? ( ^plan n -- bool )
   {: plan var:n :}
   plan PLAN-SUBSTITUTION @ MATCH nullable
      none OF false ENDOF
      some OF {: s:^ :}
         s SUBSTITUTION-TOPS @ {: tops:^ :}
         var tops VEC:COUNT < if tops var VEC:AT @ else 0 then {: t:n :}
         t s SUBSTITUTION-BASE @ > if
            s SUBSTITUTION-BINDERS @ t 1- VEC:AT BINDER-ALWAYS @
         else false then
      ENDOF
   ;MATCH ;

: BLANK-VAR? ( ^plan n -- bool )
   {: plan var:n :}
   plan PLAN-VARIABLES @ var VEC:AT NAME-KEY @ 1 < ;

\ The syntax number of a variable's name.
: NAME-NUMBER ( ^plan n -- n )
   {: plan var:n :}
   plan PLAN-VARIABLES @ var VEC:AT NAME-KEY @ ;

\ Writes byte c in names, a byte per syntax name, at each name whose variable
\ of this frame the substitution binds on every row.
: SUBSTITUTED-NAMES! ( ^plan ^u8 u8 -- )
   {: plan names:^ c:u8 :}
   plan PLAN-OUTER @ begin
      MATCH nullable
         none OF NULLABLE:NONE false ENDOF
         some OF {: l:^ :} l LAYER-BINDINGS @ {: bs:^ :}
            bs VEC:COUNT 0 ?do
               bs i VEC:AT BINDING-VAR @ {: var:n :}
               plan var SUBSTITUTED? plan var BLANK-VAR? 0= and
               plan PLAN-VARIABLES @ var VEC:AT NAME-FRAME @ plan PLAN-FRAME @ =
               and if c names plan var NAME-NUMBER + c! then
            loop l LAYER-UNDER @ true
         ENDOF
      ;MATCH
   while repeat drop ;

\ Joins o into the scope, its condition to where unless that is none; an
\ OPTIONAL's ON drops no row of the scope. k is o's variable's FIND-VAR there.
: MEET-AT ( ^plan ^VEC:vector<binding> ^binding n nullable<clause> bool -- )
   {: plan scope:^ o:^ k:n where:nullable<clause> optional:bool :}
   k 0< if
      o scope COPY-BINDING
      optional if false scope LAST BINDING-ALWAYS! then exit
   then
   scope k VEC:AT {: s:^ :}
   where MATCH nullable
      none OF ENDOF
      some OF {: w:^ :} plan s o w +MEETS drop ENDOF
   ;MATCH
   plan s o optional MERGE ;

: MEET ( ^plan ^VEC:vector<binding> ^binding nullable<clause> bool -- )
   {: plan scope:^ o:^ where:nullable<clause> optional:bool :}
   plan scope o plan scope o BINDING-VAR @ FIND-PLACE where optional MEET-AT ;

: MEET-ALL ( ^plan ^VEC:vector<binding> ^VEC:vector<binding>
      nullable<clause> bool -- )
   {: plan scope:^ list:^ where:nullable<clause> optional:bool :}
   plan scope scope VEC:COUNT list VEC:COUNT + LIST-FINDER {: f :}
   list VEC:COUNT 0 ?do
      list i VEC:AT {: o:^ :}
      plan scope o plan f scope o BINDING-VAR @ FIND-BY where optional MEET-AT
   loop plan f END-FINDER ;

\ The occurrences joined into one binding per variable, their conditions
\ to where, with room for n more.
: JOINS ( ^plan ^VEC:vector<binding> nullable<clause> n
      -- ^VEC:vector<binding> )
   {: plan list:^ where:nullable<clause> more:n :}
   plan list VEC:COUNT more + NEW-BINDINGS {: scope:^ :}
   plan scope list where false MEET-ALL scope ;

;package
