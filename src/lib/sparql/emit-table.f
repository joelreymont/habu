\ Relations as FROM items: columns, select lists, presented columns, the
\ UNION ALL text, subselects, aliases and adoption.
\
\ A union's column is native where every branch binding it has a shape of
\ one root R, R's where they differ, or a constant c that R keeps, written
\ in(c): a plain string, a canonical xsd:integer, `true` or `false`, for
\ which out(in(c)) is c. It is NULL where a branch does not bind it; one
\ bound to constants alone is native only where every branch binds it
\ always. Where the fold below leaves it S, it carries a part per root,
\ ascending by root shape, written as columns vK_i: a branch that reads a
\ union lists its columns in that union's order, which PostgreSQL needs to
\ flatten them. Each branch's part is its value of that root, else the
\ root's NULL; where the branches' roots differ or a branch's parts are
\ cast, each part's value is cast to the type its shape states, or the
\ column is a term where a part's shape states none. Where every branch
\ binds it always, natively in one root R or to a constant, and R does not
\ keep them all, it carries R's part, then a term part of shape GENERIC:
\
\   branch                  R's part    term part
\   native x                x           NULL::jsonb
\   constant c R may hold   in(c)       CASE WHEN in(c) IS NULL THEN c END
\   any other constant c    R's NULL    c
\
\ A description constant R keeps, its SQL its own literal, is written as
\ its text in R's type, in(c)'s value, wherever in(c) is above.
\
\ in, the part's shape's input function, is NULL for each term the shape
\ does not hold, so equal terms land in one part. Else the column is a
\ term. A native one has the digest and fragments every branch binding it
\ has, so PostgreSQL can push a constant's compare or a text match through
\ them into each branch.
\
\ The fold over the branches is a machine of the column's form: native
\ (N), KNOWN (K), R's part and a term part (NK), parts without a term part
\ (S), a term (T). S is made by a spread: the first branch's, or one
\ meeting N that no branch skipped. After the fold K is N where every
\ branch binds the column always and one root keeps every constant, else
\ T; NK is N where R keeps every constant, else NK where every branch binds
\ the column always, else T; S of one part is T. A source union and a
\ walk's node table fold one branch at a time and so keep no constant.
\
\   form  native t     constant  spread                 term  no binding
\   N     one root: N  NK        unskipped, no term: S  T     N
\   K     NK           K         T                      T     K
\   NK    one root: NK NK        T                      T     NK
\   S     S            T         no term part: S        T     T
\
\ A spread with a term part is a term; a column a branch after the first
\ makes is skipped. A walk reads its step union's and its node table's
\ columns as terms, so there N meeting a spread, S meeting a native and S
\ meeting a spread of other roots are T.
\
\ S and K are T past a branch that binds none, as PostgreSQL plans the
\ term faster than a NULL per part of S in each such branch, or than K's
\ constants each through `in`.
\
\ The fold holds its spreads from the plan and gives each back where its
\ column drops it; after the fold an S or NK column's is copied at its size.
\
\ [NOT] EXISTS substitutes the solution it reads (SPARQL 1.1 section
\ 18.6): each binding of a variable that solution binds meets its binding
\ once, where it is made: a slot, GRAPH's variable, BIND's, a VALUES or
\ subquery column, a walk's end. A variable it binds always is bound only
\ within a run of joins, whose slots also meet each other there. A FILTER's
\ and a BIND's expression read their scope through the substitution, and a
\ nested EXISTS substitutes that scope, the innermost solution first.
\ A MINUS substitutes so, at its fold step, a variable the solutions so far
\ and a triple of its group bind always, that no substitution binds and no
\ member of the group but its triples and FILTERs reads: a pair it compares
\ is compatible on such a variable only where equal. Another shared one
\ meets in its NOT EXISTS.

require src/lib/sparql/store.f
require src/lib/sparql/syntax.f
require src/lib/sparql/parse.f
require src/lib/sparql/validate.f
require src/lib/sparql/expression.f
require src/lib/sparql/iri.f
require src/lib/vector.f
require src/lib/sparql/statement.f
require src/lib/sparql/write.f
require src/lib/sparql/emit-plan.f
require src/lib/sparql/emit-binding.f
require src/lib/sparql/emit-candidate.f
require src/lib/sparql/emit-triple.f
require src/lib/sparql/emit-filter.f
require src/lib/sparql/emit-narrow.f

package SPARQL
private

\ The bytes a column of the binding copies: its value and the copies
\ behind it.
: COPIED ( ^binding -- n ) BINDING-SQL @ dup SQL-LEN swap COPIES + ;

\ The bytes a read of a value written at each read may copy, doubled by a
\ value read twice: 100 chained BINDs copied into their readers took the
\ planner 2.9 GB.
4096 constant MOST-COPIED

\ Gives column c's spread, where it has one, back to the plan.
: SPARE-SPREAD ( ^plan ^binding -- )
   {: plan c:^ :} c BINDING-SPREAD @ MATCH nullable
      none OF ENDOF
      some OF
         plan PLAN-SPREADS @ VEC:PUSH !  NULLABLE:NONE c BINDING-SPREAD !
      ENDOF
   ;MATCH ;

\ c becomes a term column.
: TERM-COLUMN ( ^plan ^binding -- )
   {: plan c:^ :} GENERIC c BINDING-SHAPE ! false c BINDING-TYPED!
   plan c SPARE-SPREAD ;

\ Where a part of shape t, of a root spread sp has no part of, goes: before
\ the first part of a later root or the term part; a term part goes last.
: PART-PLACE ( ^plan ^spread n -- n )
   {: plan sp:^ t:n :}
   t 0< if sp PART-COUNT exit then
   sp PART-COUNT 0 ?do
      sp i PART-AT SPREAD-PART-SHAPE @ {: x:n :}
      x 0< if i unloop exit then
      plan x ROOT plan t ROOT > if i unloop exit then
   loop sp PART-COUNT ;

\ Parts i and j of spread sp trade places.
: SWAP-PARTS ( ^spread n n -- )
   {: sp:^ i:n j:n :} sp i PART-AT {: p:^ :} sp j PART-AT {: q:^ :}
   p SPREAD-PART-SHAPE @ q SPREAD-PART-SHAPE @
   p SPREAD-PART-SHAPE ! q SPREAD-PART-SHAPE !
   p SPREAD-PART-SOURCE @ q SPREAD-PART-SOURCE @
   p SPREAD-PART-SOURCE ! q SPREAD-PART-SOURCE ! ;

\ Folds shape t into the spread: the part of t's root takes their UNITED
\ shape, else t adds one at its PART-PLACE.
: +ROOT-PART ( ^plan ^spread n -- )
   {: plan sp:^ t:n :}
   sp PART-COUNT 0 ?do
      sp i PART-AT {: p:^ :} p SPREAD-PART-SHAPE @ {: x:n :}
      plan x t ONE-ROOT? if
         plan x t UNITED p SPREAD-PART-SHAPE ! unloop exit
      then
   loop
   plan sp t PART-PLACE {: k:n :} sp PART-COUNT {: last:n :}
   sp SPREAD-PARTS @ VEC:PUSH {: p:^ :}
   t p SPREAD-PART-SHAPE !
   s" " 0 PART-SOURCE-NAMED p SPREAD-PART-SOURCE !
   last k ?do sp i last SWAP-PARTS loop ;

\ A spread of no parts: the last given back, its room kept, else a new
\ one in the syntax arena.
: HELD-SPREAD ( ^plan -- ^spread )
   {: plan :} plan PLAN-SPREADS @ {: held:^ :} held VEC:COUNT {: k:n :}
   k 0 > if
      held k 1- VEC:AT @  held k 1- VEC:RESIZE-N
      dup SPREAD-PARTS @ 0 VEC:RESIZE exit
   then
   plan SYNTAX-AL {: al:^ :} al [type] spread ALLOC:NEW {: c:^ :}
   s" " c SPREAD-ALIAS ! NULLABLE:NONE c SPREAD-CHOSEN !
   al 0 [type] spread-part VEC:NEW c SPREAD-PARTS ! c ;

\ A part per root of spread sp.
: ROOT-PARTS ( ^plan ^spread -- ^spread )
   {: plan sp:^ :}
   plan HELD-SPREAD {: c:^ :}
   sp PART-COUNT 0 ?do plan c sp i PART-AT SPREAD-PART-SHAPE @ +ROOT-PART loop
   c ;

\ A part of t's root then a term part.
: TERM-PARTS ( ^plan n -- ^spread )
   {: plan t:n :}
   plan HELD-SPREAD {: c:^ :}
   plan c plan t ROOT +ROOT-PART plan c GENERIC +ROOT-PART c ;

\ Whether spread sp has a part of shape t's root.
: HAS-ROOT? ( ^plan ^spread n -- bool )
   {: plan sp:^ t:n :}
   sp PART-COUNT 0 ?do
      plan sp i PART-AT SPREAD-PART-SHAPE @ t ONE-ROOT? if
         true unloop exit
      then
   loop false ;

\ Whether every part of a has a part of its root in b.
: ROOTS-IN? ( ^plan ^spread ^spread -- bool )
   {: plan a:^ b:^ :}
   a PART-COUNT 0 ?do
      plan b a i PART-AT SPREAD-PART-SHAPE @ HAS-ROOT? 0= if
         false unloop exit
      then
   loop true ;

\ Whether every part of spread sp has a shape that states its `type`.
: TYPES-STATED? ( ^plan ^spread -- bool )
   {: plan sp:^ :}
   sp PART-COUNT 0 ?do
      plan sp i PART-AT SPREAD-PART-SHAPE @ SHAPE@ SHAPE-TYPE @ STR:LEN 0= if
         false unloop exit
      then
   loop true ;

\ Column c folds y's spread ys by the header's machine.
: +SPREAD-FORM ( ^plan ^binding ^binding ^spread bool -- )
   {: plan c:^ y:^ ys:^ meet:bool :}
   ys TERM-PART? if plan c TERM-COLUMN exit then
   c BINDING-SPREAD @ MATCH nullable
      none OF
         meet c BINDING-SHAPE @ -1 > and c BINDING-SKIPPED? 0= and 0= if
            plan c TERM-COLUMN exit
         then
         plan HELD-SPREAD dup plan swap c BINDING-SHAPE @ +ROOT-PART
         dup NULLABLE:SOME c BINDING-SPREAD ! GENERIC c BINDING-SHAPE !
      ENDOF
      some OF {: cs:^ :}
         cs TERM-PART? if plan c TERM-COLUMN exit then
         cs
      ENDOF
   ;MATCH {: sp:^ :}
   plan sp ys ROOTS-IN? plan ys sp ROOTS-IN? and 0= if
      meet 0= if plan c TERM-COLUMN exit then
      true c BINDING-TYPED!
   then
   y BINDING-TYPED? if true c BINDING-TYPED! then
   ys PART-COUNT 0 ?do
      plan sp ys i PART-AT SPREAD-PART-SHAPE @ +ROOT-PART
   loop
   c BINDING-TYPED? plan sp TYPES-STATED? 0= and if plan c TERM-COLUMN then ;

\ The form of a binding with no spread as a union folds it: KNOWN for any
\ constant, else its shape.
: UNION-FORM ( ^binding -- n )
   {: y:^ :} y BINDING-SHAPE @ {: t:n :}
   t GENERIC = y BINDING-TERM @ STR:LEN 0<> and if KNOWN else t then ;

\ Column c, of spread cs, folds y, which has none, by the header's machine;
\ S taking a native y is TYPED unless y's root is its one part.
: +PARTS-FORM ( ^plan ^binding ^spread ^binding bool -- )
   {: plan c:^ cs:^ y:^ meet:bool :}
   y UNION-FORM {: t:n :}
   cs TERM-PART? if
      t KNOWN = if exit then
      plan cs 0 PART-AT SPREAD-PART-SHAPE @ t ONE-ROOT? if
         plan cs t +ROOT-PART exit
      then
   then
   meet t -1 > and cs TERM-PART? 0= and if
      cs PART-COUNT 1 = plan cs t HAS-ROOT? and 0= if true c BINDING-TYPED! then
      plan cs t +ROOT-PART
      c BINDING-TYPED? plan cs TYPES-STATED? 0= and if plan c TERM-COLUMN then
      exit
   then plan c TERM-COLUMN ;

\ Column c of form f folds y of shape t, neither a spread, one or both
\ KNOWN: K while both are, NK of the native one, as KNOWN is below every
\ shape, else T.
: +KNOWN-FORM ( ^plan ^binding n n -- )
   {: plan c:^ f:n t:n :}
   f KNOWN = t KNOWN = and if exit then
   f GENERIC = t GENERIC = or if plan c TERM-COLUMN exit then
   plan f t max TERM-PARTS NULLABLE:SOME c BINDING-SPREAD !
   GENERIC c BINDING-SHAPE ! ;

\ Folds branch binding y into column c by the header's machine; a native
\ and a spread meet only where meet.
: +BRANCH-FORM ( ^plan ^binding ^binding bool -- )
   {: plan c:^ y:^ meet:bool :}
   y BINDING-SPREAD @ MATCH nullable
      none OF ENDOF
      some OF {: ys:^ :} plan c y ys meet +SPREAD-FORM exit ENDOF
   ;MATCH
   c BINDING-SPREAD @ MATCH nullable
      none OF ENDOF
      some OF {: cs:^ :} plan c cs y meet +PARTS-FORM exit ENDOF
   ;MATCH
   c BINDING-SHAPE @ {: f:n :} y UNION-FORM {: t:n :}
   f KNOWN = t KNOWN = or if plan c f t +KNOWN-FORM exit then
   f 0< if exit then
   plan f t ONE-ROOT? if plan f t UNITED c BINDING-SHAPE ! exit then
   plan c TERM-COLUMN ;

\ Column c, made for y, the first branch binding it: S of y's spread's
\ roots where the branch is the union's first and y has no term part.
: FIRST-FORM ( ^plan ^binding ^binding bool -- )
   {: plan c:^ y:^ first:bool :}
   y BINDING-SPREAD @ MATCH nullable
      none OF exit ENDOF
      some OF ENDOF
   ;MATCH {: sp:^ :}
   first 0= if exit then
   sp TERM-PART? if exit then
   plan sp ROOT-PARTS {: rs:^ :} rs NULLABLE:SOME c BINDING-SPREAD !
   y BINDING-TYPED? c BINDING-TYPED!
   rs PART-COUNT 1 > if
      s" " c BINDING-DIGEST ! s" " c BINDING-FRAGMENTS !
   then ;

\ Whether column c is NK.
: TERM-BESIDE? ( ^binding -- bool )
   BINDING-SPREAD @ MATCH nullable
      none OF false ENDOF
      some OF TERM-PART? ENDOF
   ;MATCH ;

\ Whether an index serves `=` on branch binding y: an indexed column, a
\ literal or a constant.
: BRANCH-INDEXED? ( ^binding -- bool )
   {: y:^ :} y BINDING-INDEXED? y BINDING-LITERAL? or y BINDING-TERM @ STR:LEN 0<> or ;

\ Folds branch bindings bs, the first where first holds, into the union's
\ columns; a new column's rel, of ts, is never written: it holds the
\ column's copies.
: +BRANCH-COLUMNS ( ^plan ^VEC:vector<binding> bool bool ^VEC:vector<binding>
      ^texts -- )
   {: plan cols:^ first:bool meet:bool bs:^ ts:^ :}
   cols VEC:COUNT 0 ?do
      cols i VEC:AT {: c:^ :}
      bs c BINDING-VAR @ FIND-VAR {: k:n :}
      k 0< if
         false c BINDING-ALWAYS! true c BINDING-SKIPPED!
         c BINDING-SPREAD @ NULLABLE:SOME? c TERM-BESIDE? 0= and
         if plan c TERM-COLUMN then
      else
         bs k VEC:AT {: y:^ :}
         y BINDING-ALWAYS? 0= if false c BINDING-ALWAYS! then
         y BINDING-RAISES? if true c BINDING-RAISES! then
         y BRANCH-INDEXED? 0= if false c BINDING-INDEXED! then
         plan c y meet +BRANCH-FORM
         c BINDING-SHAPE @ GENERIC =
         c BINDING-DIGEST @ y BINDING-DIGEST @ STR:= 0= or
         if s" " c BINDING-DIGEST ! then
         c BINDING-SHAPE @ GENERIC =
         c BINDING-FRAGMENTS @ y BINDING-FRAGMENTS @ STR:= 0= or
         if s" " c BINDING-FRAGMENTS ! then
         c BINDING-SQL @ {: v:^ :} v REL-COPIES@ y COPIED max v REL-COPIES!
         v REL-COPIES@ c BINDING-SPREAD @ SET-PART-COPIES
      then
   loop
   bs VEC:COUNT 0 ?do
      bs i VEC:AT {: y:^ :}
      cols y BINDING-VAR @ FIND-VAR 0< if
         cols y BINDING-VAR @ y UNION-FORM ts NEW-REL s" " BIND
         cols LAST {: c:^ :}
         first y BINDING-ALWAYS? and c BINDING-ALWAYS!
         first 0= c BINDING-SKIPPED!  y BINDING-RAISES? c BINDING-RAISES!
         y BRANCH-INDEXED? c BINDING-INDEXED!
         y BINDING-DIGEST @ c BINDING-DIGEST !
         y BINDING-FRAGMENTS @ c BINDING-FRAGMENTS !
         y COPIED {: copied:n :} copied c BINDING-SQL @ REL-COPIES!
         plan c y first FIRST-FORM
         copied c BINDING-SPREAD @ SET-PART-COPIES
      then
   loop ;

\ Whether root k keeps each constant a branch binds var to.
: ALL-KEPT? ( ^plan ^VEC:vector<relation> n n -- bool )
   {: plan branches:^ var:n k:n :}
   branches VEC:COUNT 0 ?do
      branches i VEC:AT RELATION-BINDINGS @ {: bs:^ :}
      bs var FIND-VAR {: at:n :}
      at -1 > if
         bs at VEC:AT {: y:^ :}
         y UNION-FORM KNOWN = if
            plan k plan y BINDING-TERM @ TEXT-KNOWN KEEPS? 0=
            if false unloop exit then
         then
      then
   loop true ;

\ The root that keeps every constant K or NK column c folded, NK's its
\ first part's, else GENERIC.
: KEEPING-ROOT ( ^plan ^VEC:vector<relation> ^binding -- n )
   {: plan branches:^ c:^ :}
   c BINDING-VAR @ {: var:n :} c BINDING-SPREAD @ MATCH nullable
      none OF ENDOF
      some OF {: sp:^ :}
         sp 0 PART-AT SPREAD-PART-SHAPE @ {: k:n :}
         plan branches var k ALL-KEPT? if k else GENERIC then exit
      ENDOF
   ;MATCH
   plan [: branches var rot ALL-KEPT? ;] ROOT-OF ;

\ Each NK or always bound K column with a KEEPING-ROOT becomes N of it.
: KEEP-CONSTANTS ( ^plan ^VEC:vector<relation> ^VEC:vector<binding> -- )
   {: plan branches:^ cols:^ :}
   cols VEC:COUNT 0 ?do
      cols i VEC:AT {: c:^ :}
      c BINDING-SHAPE @ KNOWN = c BINDING-ALWAYS? and c TERM-BESIDE? or if
         plan branches c KEEPING-ROOT {: k:n :}
         k -1 > if k c BINDING-SHAPE ! plan c SPARE-SPREAD then
      then
   loop ;

\ Column c's spread, where it has one, copied to the syntax arena at its
\ size; the held one goes back to the plan.
: LASTING-SPREAD ( ^plan ^binding -- )
   {: plan c:^ :} c BINDING-SPREAD @ MATCH nullable
      none OF ENDOF
      some OF {: sp:^ :}
         plan SYNTAX-AL sp COPY-SPREAD  plan c SPARE-SPREAD
         NULLABLE:SOME c BINDING-SPREAD !
      ENDOF
   ;MATCH ;

\ Each column the fold left K, NK not always bound, or S of one part
\ becomes T; each other column's spread is copied to last the compile.
: END-COLUMNS ( ^plan ^VEC:vector<binding> -- )
   {: plan cols:^ :}
   cols VEC:COUNT 0 ?do
      cols i VEC:AT {: c:^ :}
      c BINDING-ALWAYS? 0= c TERM-BESIDE? and c BINDING-SHAPE @ KNOWN = or
      c BINDING-SPREAD @ MATCH nullable
         none OF ENDOF
         some OF PART-COUNT 1 = or ENDOF
      ;MATCH
      if plan c TERM-COLUMN then
      plan c LASTING-SPREAD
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

: +PROBES ( ^plan ^item ^VEC:vector<binding> -- )
   {: plan it:^ bs:^ :}
   it ITEM-COLUMNS @ MATCH nullable none OF exit ENDOF some OF ENDOF
   ;MATCH {: cols:^ :}
   it ITEM-PROBES @ MATCH nullable none OF exit ENDOF some OF ENDOF
   ;MATCH {: xs:^ :}
   cols VEC:COUNT 0 ?do
      cols i VEC:AT BINDING-VAR @ {: var:n :}
      bs var FIND-VAR {: k:n :}
      k -1 > if
         bs k VEC:AT BINDING-SHAPE @ {: t:n :}
         t 0< 0= bs k VEC:AT BINDING-INDEXED? and if
            plan xs var PROBE-OF PROBE-ROOTS @ plan t ROOT +BIT
         then
      then
   loop ;

\ The union's columns, of the allocator, their rels of ts.
: COLUMNS-IN ( ^plan ^ALLOC:allocator ^texts ^VEC:vector<relation>
      -- ^VEC:vector<binding> )
   {: plan al:^ ts:^ branches:^ :}
   al 0 BINDINGS-IN {: cols:^ :} plan IN-STEPS? 0= {: meet:bool :}
   branches VEC:COUNT 0 ?do
      plan cols i 0= meet branches i VEC:AT RELATION-BINDINGS @ ts
      +BRANCH-COLUMNS
   loop plan branches cols KEEP-CONSTANTS plan cols END-COLUMNS cols ;

: COLUMNS ( ^plan ^VEC:vector<relation> -- ^VEC:vector<binding> )
   {: plan branches:^ :} plan plan AL plan TEXTS branches COLUMNS-IN ;

\ The bindings of bs of the listed variables it binds always.
: KEEP-READ ( ^plan ^VEC:vector<n> ^VEC:vector<binding>
      -- ^VEC:vector<binding> )
   {: plan vars:^ bs:^ :}
   plan 0 NEW-BINDINGS {: cols:^ :}
   vars VEC:COUNT 0 ?do
      bs vars i VEC:AT @ FIND-VAR {: k:n :}
      k -1 > if
         bs k VEC:AT {: b:^ :}
         b BINDING-ALWAYS? if b cols COPY-BINDING then
      then
   loop cols ;

\ s takes every field of o.
: MOVE-BINDING ( ^binding ^binding -- )
   {: s:^ o:^ :} o @ s ! ;

\ r drops its binding of the variable; the later bindings move down.
: FORGET ( ^plan ^relation n -- )
   {: plan r:^ var:n :}
   r RELATION-BINDINGS @ {: bs:^ :}
   bs var FIND-VAR {: k:n :}
   bs VEC:COUNT 1- k ?do bs i VEC:AT bs i 1+ VEC:AT MOVE-BINDING loop
   bs bs VEC:COUNT 1- VEC:RESIZE-N plan bs k LOWERED ;

\ The fresh variables a path made that the scope and occs bind: occs is the
\ second of the two items that mention each, so nothing reads them later.
: SETTLED ( ^plan ^VEC:vector<binding> ^VEC:vector<binding>
      -- nullable<VEC:vector<n>> )
   {: plan scope:^ occs:^ :}
   plan PLAN-FRESH @ {: fresh :}
   INDEXES occs VEC:COUNT 0 ?do
      occs i VEC:AT BINDING-VAR @ {: var:n :}
      fresh var NUMBER-LISTED? if
         scope var FIND-VAR -1 > if plan swap var +INDEX then
      then
   loop ;

: FORGET-ALL ( ^plan ^relation nullable<VEC:vector<n>> -- )
   {: plan r:^ list :}
   list MATCH nullable none OF exit ENDOF some OF ENDOF ;MATCH {: vars:^ :}
   vars VEC:COUNT 0 ?do plan r vars i VEC:AT @ FORGET loop ;

\ Forgets r's bindings of variables SUBSTITUTED?, once their slots have met;
\ where it forgets one, r is RELATION-SUBSTITUTED?.
: UNSUBSTITUTE ( ^plan ^relation -- )
   {: plan r:^ :}
   plan PLAN-SUBSTITUTION @ NULLABLE:SOME? 0= if exit then
   plan WORK-ARENA {: work:^ :}
   work ARENA:MARK {: mark:n :}
   r RELATION-BINDINGS @ {: bs:^ :}
   INDEXES bs VEC:COUNT 0 ?do
      bs i VEC:AT BINDING-VAR @ {: var:n :}
      plan var SUBSTITUTED? if plan swap var +WORK-INDEX then
   loop {: vars :}
   vars NULLABLE:SOME? if true r RELATION-SUBSTITUTED! then
   plan r vars FORGET-ALL
   work mark ARENA:CUT ;

\ The bindings whose variables UNSUBSTITUTE keeps, in a new list.
: UNSUBSTITUTED ( ^plan ^VEC:vector<binding> -- ^VEC:vector<binding> )
   {: plan bs:^ :}
   plan bs VEC:COUNT NEW-BINDINGS {: kept:^ :}
   bs VEC:COUNT 0 ?do
      bs i VEC:AT {: b:^ :}
      plan b BINDING-VAR @ SUBSTITUTED? 0= if b kept COPY-BINDING then
   loop kept ;

\ Appends ` FROM ` with from as it is now, since it may grow.
: +FROM-OF ( ^rel ^rel -- )
   {: out:^ from:^ :}
   from EMPTY? 0= if out s"  FROM " +TEXT out from +VIEW then ;

\ Appends ` FROM ` and ` WHERE ` with r's FROM and WHERE as they are
\ now, since either may grow. Where the FROM holds an open scan slot and r
\ is not WHOLE?, every open slot keeps F: every level over the statement's
\ groups is written here.
: +FROM-WHERE ( ^plan ^rel ^relation -- )
   {: plan out:^ r:^ :}
   plan PLAN-SCANS @ MATCH nullable
      none OF ENDOF
      some OF drop
         r RELATION-FROM @ OPENS? if
            r WHOLE? 0= if NULLABLE:NONE plan PLAN-SCANS ! then
         then
      ENDOF
   ;MATCH
   out r RELATION-FROM @ +FROM-OF plan out r RELATION-WHERE @ +WHERE ;

\ Appends the binding's value in form shape: a term, else native as it is,
\ a description constant the shape keeps in its type, else through `in`.
: +VALUE ( ^plan ^rel ^binding n -- )
   {: plan v:^ b:^ shape:n :}
   shape 0< if plan v b +TERM exit then
   b BINDING-SHAPE @ 0< if
      plan v shape b +OWN-TYPED? 0= if
         v plan shape SHAPE@ SHAPE-IN @ b +CALL-OF
      then
   else v b +BINDING then ;

\ Appends ` p`, where named ` p AS vK_i`, for each part of sp, b's spread,
\ `,` between two.
: +PART-COLUMNS ( ^plan ^rel ^binding ^spread bool -- )
   {: plan v:^ b:^ sp:^ named:bool :}
   sp PART-COUNT 0 ?do
      i 0<> if v s" ," +SQL then
      v s"  " +SQL plan v sp i PART-AT sp SPREAD-ALIAS @ +PART-UNDER
      named if v s"  AS " +SQL v b BINDING-VAR @ i +PART-NAME then
   loop ;

\ Appends ` x`, where named ` x AS vK`, the binding as a column of form
\ shape; one with a spread as its parts.
: +COLUMN-AS ( ^plan ^rel ^binding n bool -- )
   {: plan v:^ b:^ shape:n named:bool :}
   b BINDING-SPREAD @ MATCH nullable
      none OF ENDOF
      some OF {: sp:^ :} plan v b sp named +PART-COLUMNS exit ENDOF
   ;MATCH
   v s"  " +SQL plan v b shape +VALUE
   named if v s"  AS " +SQL v b BINDING-VAR @ +NAME then ;

: +COLUMN ( ^plan ^rel ^binding n -- ) true +COLUMN-AS ;

\ The entries +COLUMN-AS writes for b: a spread's parts, else one.
: COLUMN-ENTRIES ( ^binding -- n )
   BINDING-SPREAD @ MATCH nullable
      none OF 1 ENDOF
      some OF PART-COUNT ENDOF
   ;MATCH ;

\ The SQL columns of bindings bs.
: SQL-WIDTH ( ^VEC:vector<binding> -- n )
   {: bs:^ :}
   0 bs VEC:COUNT 0 ?do bs i VEC:AT COLUMN-ENTRIES + loop ;

\ The rel's text as PostgreSQL's parser reads it, in the work arena.
: PLAIN-TEXT ( ^plan ^rel -- str )
   {: plan r:^ :}
   plan WORK-AL {: al:^ :} al VEC:NEW-BYTES {: v:^ :}
   v r SQL-LEN VEC:RESERVE-N v r WRITE-REL v al DROP-BRACKETS v VEC:BYTES ;

\ Whether an entry +COLUMN writes for b writes key, so PostgreSQL sorts,
\ groups or partitions by it and adds no entry.
: HOLDS-KEY? ( ^plan ^binding str -- bool )
   {: plan b:^ key:str :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   b BINDING-SPREAD @ MATCH nullable
      none OF
         plan b BINDING-SQL @ PLAIN-TEXT key STR:=
         work mark ARENA:CUT exit
      ENDOF
      some OF ENDOF
   ;MATCH {: sp:^ :}
   work ARENA:ALLOCATOR NEW-TEXTS {: ts:^ :}
   sp PART-COUNT 0 ?do
      ts NEW-REL {: v:^ :}
      plan v sp i PART-AT sp SPREAD-ALIAS @ +PART-UNDER
      plan v PLAIN-TEXT key STR:= if
         work mark ARENA:CUT true unloop exit
      then
   loop work mark ARENA:CUT false ;

\ Whether an entry of bs's columns writes key.
: LISTS-KEY? ( ^plan ^VEC:vector<binding> str -- bool )
   {: plan bs:^ key:str :}
   bs VEC:COUNT 0 ?do
      plan bs i VEC:AT key HOLDS-KEY? if true unloop exit then
   loop false ;

\ Appends NULL typed as form shape: of the type the shape states, else
\ through its `in`, which PostgreSQL inlines while it plans.
: +NULL ( ^plan ^rel n -- )
   {: plan v:^ shape:n :}
   shape 0< if v s" NULL::jsonb" +SQL exit then
   plan shape SHAPE@ {: y:^ :} y SHAPE-TYPE @ {: t:str :}
   t STR:LEN 0= if v y SHAPE-IN @ s" NULL::jsonb" +CALL exit then
   v s" NULL::" +SQL v t +SQL ;

\ Appends each of c's column names after prefix: `vK`, or its spread's
\ parts' `vK_i`, `, ` between two.
: +COLUMN-NAMES ( ^rel str ^binding -- )
   {: v:^ prefix:str c:^ :}
   c BINDING-VAR @ {: var:n :} c BINDING-SPREAD @ MATCH nullable
      none OF v prefix +SQL v var +NAME exit ENDOF
      some OF ENDOF
   ;MATCH {: sp:^ :}
   sp PART-COUNT 0 ?do
      i 0<> if v s" , " +SQL then
      v prefix +SQL v var i +PART-NAME
   loop ;

\ Appends `SELECT columns`, the bindings bs. PostgreSQL names a union's
\ columns by its first branch, so only that one's are named.
: +SELECT-COLUMNS ( ^plan ^rel ^VEC:vector<binding> bool -- )
   {: plan out:^ bs:^ named:bool :}
   plan bs SQL-WIDTH CHECK-WIDTH
   out s" SELECT" +SQL
   bs VEC:COUNT 0 ?do
      i 0<> if out s" ," +SQL then
      bs i VEC:AT {: b:^ :}
      plan out b b BINDING-SHAPE @ named +COLUMN-AS
   loop ;

\ +SELECT-COLUMNS of the relation's bindings.
: +SELECT-AS ( ^plan ^rel ^relation bool -- )
   {: plan out:^ r:^ named:bool :}
   plan out r RELATION-BINDINGS @ named +SELECT-COLUMNS ;

: +SELECT-LIST ( ^plan ^rel ^relation -- ) true +SELECT-AS ;

\ Appends `SELECT columns FROM ... WHERE ...`, the relation's solutions.
: +SELECT ( ^plan ^rel ^relation -- )
   {: plan out:^ r:^ :}
   plan out r +SELECT-LIST plan out r +FROM-WHERE ;

\ The same with x, their row number, as a last column rn; answers its SQL
\ columns. No variable's column takes the name rn.
: +NUMBERED ( ^plan ^rel ^relation str -- n )
   {: plan out:^ r:^ x:str :}
   r RELATION-BINDINGS @ SQL-WIDTH 1+ {: width:n :}
   plan width CHECK-WIDTH
   plan out r +SELECT-LIST
   r RELATION-BINDINGS @ VEC:COUNT 0<> if out s" ," +SQL then
   out s"  " +SQL out x +SQL out s"  AS rn" +SQL
   plan out r +FROM-WHERE width ;

\ Appends constant y in a part of shape x: in x's type where y is a
\ description constant x keeps, else in(y) where x holds it, else x's NULL.
: +KNOWN-PART ( ^plan ^rel ^binding n -- )
   {: plan v:^ y:^ x:n :}
   plan x y BINDING-TERM @ HOLDS-KNOWN? 0= if plan v x +NULL exit then
   plan v x y +OWN-TYPED? 0= if v plan x SHAPE@ SHAPE-IN @ y +CALL-OF then ;

\ Appends constant y in the term part beside a part of shape x: y where
\ x's in(y) is NULL, else NULL.
: +KNOWN-TERM ( ^plan ^rel ^binding n -- )
   {: plan v:^ y:^ x:n :}
   plan x y BINDING-TERM @ HOLDS-KNOWN? 0= if v y +BINDING exit then
   v s" CASE WHEN " +SQL plan v y x +KNOWN-PART
   v s"  IS NULL THEN " +SQL v y +BINDING v s"  END" +SQL ;

\ Appends y, a native or constant branch binding, in the part of shape x
\ of NK spread sp, by the header's table.
: +NK-PART ( ^plan ^rel ^binding ^spread n -- )
   {: plan v:^ y:^ sp:^ x:n :}
   y UNION-FORM KNOWN = if
      x 0< if plan v y sp 0 PART-AT SPREAD-PART-SHAPE @ +KNOWN-TERM
      else plan v y x +KNOWN-PART then exit
   then
   x 0< if plan v GENERIC +NULL else v y +BINDING then ;

\ Appends y's value of part x's root, else x's NULL; where typed `(v)::T`,
\ T x's type: PostgreSQL flattens a UNION ALL only where its leaves agree.
: +S-PART ( ^plan ^rel ^binding n bool -- )
   {: plan v:^ y:^ x:n typed:bool :}
   y BINDING-SPREAD @ MATCH nullable
      none OF
         plan x y BINDING-SHAPE @ ONE-ROOT?
         if y BINDING-SQL @ NULLABLE:SOME else NULLABLE:NONE then
      ENDOF
      some OF {: ys:^ :}
         plan x ys ROOT-COLUMNS dup EMPTY?
         if drop NULLABLE:NONE else NULLABLE:SOME then
      ENDOF
   ;MATCH MATCH nullable
      none OF plan v x +NULL ENDOF
      some OF {: w:^ :}
         plan x SHAPE@ SHAPE-TYPE @ {: t:str :}
         typed if v s" (" +SQL v w +REL v s" )::" +SQL v t +SQL
         else v w +REL then
      ENDOF
   ;MATCH ;

\ Branch binding y's value in part i of spread sp, a rel of ts: +S-PART's
\ in S where y is native or typed, else y's own part, else +NK-PART's.
: PRESENTED-PART ( ^plan ^texts ^binding ^spread n bool -- ^rel )
   {: plan ts:^ y:^ sp:^ i:n typed:bool :}
   sp i PART-AT SPREAD-PART-SHAPE @ {: x:n :}
   y BINDING-SPREAD @ MATCH nullable
      none OF true ENDOF
      some OF drop typed ENDOF
   ;MATCH sp TERM-PART? 0= and if
      ts NEW-REL {: out:^ :}
      plan ts [: plan out y x typed +S-PART out ;] IN-TEXTS-REL exit
   then
   y BINDING-SPREAD @ MATCH nullable
      none OF ts NEW-REL {: v:^ :} plan v y sp x +NK-PART v exit ENDOF
      some OF ENDOF
   ;MATCH {: ys:^ :}
   x -1 > if plan ts [: plan x ys ROOT-COLUMNS ;] IN-TEXTS-REL exit then
   ts NEW-REL {: w:^ :}
   plan w ys LAST-PART ys SPREAD-ALIAS @ +PART-UNDER w ;

\ Column c's spread sp's parts as branch binding y presents them: each
\ part's sql its PRESENTED-PART, in ts.
: PRESENTED-SPREAD ( ^plan ^texts ^binding ^binding ^spread -- ^spread )
   {: plan ts:^ y:^ c:^ sp:^ :}
   ts TEXTS-AL @ {: al:^ :}
   al sp PART-COUNT [type] spread-part VEC:NEW-N {: ps:^ :}
   sp PART-COUNT 0 ?do
      ps i VEC:AT {: p:^ :} sp i PART-AT SPREAD-PART-SHAPE @ {: x:n :}
      x p SPREAD-PART-SHAPE !
      plan ts y sp i c BINDING-TYPED? PRESENTED-PART PART-SOURCE-WRITTEN
      p SPREAD-PART-SOURCE !
   loop
   al [type] spread ALLOC:NEW {: c:^ :}
   s" " c SPREAD-ALIAS ! ps c SPREAD-PARTS ! NULLABLE:NONE c SPREAD-CHOSEN ! c ;

\ Whether no two parts of spread sp are of one root; a term part has none.
: ROOTS-APART? ( ^plan ^spread -- bool )
   {: plan sp:^ :}
   sp PART-COUNT 0 ?do
      sp PART-COUNT i 1+ ?do
         plan sp j PART-AT SPREAD-PART-SHAPE @ sp i PART-AT SPREAD-PART-SHAPE @
         ONE-ROOT? if false unloop unloop exit then
      loop
   loop true ;

\ Whether y's value, or each part of it, is in column c's form computed
\ from nothing: y's column, the constant it is, or NULL.
: KEPT-COLUMN? ( ^plan ^binding ^binding -- bool )
   {: plan y:^ c:^ :}
   c BINDING-SPREAD @ {: sp :} y BINDING-SPREAD @ {: ys :}
   y UNION-FORM KNOWN = {: constant:bool :}
   sp MATCH nullable
      none OF ENDOF
      some OF {: s:^ :}
         constant if
            plan s 0 PART-AT SPREAD-PART-SHAPE @ y BINDING-TERM @
            HOLDS-KNOWN? 0= exit
         then
      ENDOF
   ;MATCH
   constant y BINDING-COLUMN? or 0= if false exit then
   ys MATCH nullable
      none OF ENDOF
      some OF {: t:^ :}
         sp MATCH nullable
            none OF false ENDOF
            some OF drop plan t ROOTS-APART? ENDOF
         ;MATCH exit
      ENDOF
   ;MATCH
   sp NULLABLE:SOME? if true exit then
   y BINDING-SHAPE @ 0< if c BINDING-SHAPE @ 0< else c BINDING-SHAPE @ -1 > then ;

\ Binds c's variable to branch b's value in c's form, NULL, a constant an
\ index serves, where b binds none, in ts; a spread column, which every branch
\ binds, to it in each part.
: +PRESENTED ( ^plan ^texts ^VEC:vector<binding> ^relation ^binding -- )
   {: plan ts:^ list:^ b:^ c:^ :}
   c BINDING-VAR @ {: var:n :} c BINDING-SHAPE @ {: shape:n :}
   c BINDING-SPREAD @ {: sp :}
   b RELATION-BINDINGS @ {: bs:^ :}
   bs var FIND-VAR {: k:n :}
   k 0< if
      ts NEW-REL {: v:^ :}
      plan v shape +NULL list var shape v s" " BIND
      false list LAST BINDING-ALWAYS! true list LAST BINDING-COLUMN!
      true list LAST BINDING-INDEXED! exit
   then
   bs k VEC:AT {: y:^ :}
   sp MATCH nullable
      none OF ts NEW-REL {: w:^ :} plan w y shape +VALUE w NULLABLE:NONE ENDOF
      some OF {: s:^ :}
         plan ts y c s PRESENTED-SPREAD {: q:^ :}
         plan ts [: plan q [: drop true ;] TERM-COLUMNS ;] IN-TEXTS-REL
         q NULLABLE:SOME
      ENDOF
   ;MATCH {: v:^ p :}
   list var shape v s" " BIND list LAST {: o:^ :}
   y BINDING-ALWAYS? o BINDING-ALWAYS! p o BINDING-SPREAD !
   y BINDING-RAISES? o BINDING-RAISES!
   plan y c KEPT-COLUMN? dup o BINDING-COLUMN! y BRANCH-INDEXED? and
   o BINDING-INDEXED! ;

\ Branch b as the union of columns cols presents it, u and its values
\ in the work arena: the values are of transient texts.
: PRESENTED ( ^plan ^relation ^VEC:vector<binding> -- ^relation )
   {: plan b:^ cols:^ :}
   plan WORK-AL {: al:^ :}
   al NEW-TRANSIENT {: ts:^ :}
   al [type] relation ALLOC:NEW {: u:^ :}
   b RELATION-FROM @ b RELATION-WHERE @ al cols VEC:COUNT BINDINGS-IN
   u INIT-RELATION b RELATION-JOINED? u RELATION-JOINED!
   b RELATION-PARENS? u RELATION-PARENS!
   b RELATION-READ @ u RELATION-READ ! b u TABLES-TO
   cols VEC:COUNT 0 ?do
      cols i VEC:AT {: c:^ :}
      plan ts u RELATION-BINDINGS @ b c +PRESENTED
   loop u ;

\ A NULL chain: a rel of columns, each a text that may take several
\ pieces, and the last piece of each.
STRUCTURE chain DERIVE addr
   FIELD rel ^rel
   FIELD ends ^VEC:vector<nullable<piece>>
;STRUCTURE

\ The NULL chain of presented columns cs, of out's texts: column k as a
\ later branch binding none of it writes it, `, NULL`.
: NULL-CHAIN ( ^plan ^rel ^VEC:vector<binding> -- ^chain )
   {: plan out:^ cs:^ :}
   out REL-TEXTS @ {: ts:^ :} ts TEXTS-AL @ {: al:^ :}
   ts NEW-REL {: ch:^ :}
   al cs VEC:COUNT [type] nullable<piece> VEC:NEW-N {: ends:^ :}
   cs VEC:COUNT 0 ?do
      i 0<> if ch s" ," +SQL then
      cs i VEC:AT {: c:^ :}
      ch s"  " +SQL plan ch c BINDING-SHAPE @ +NULL ch NULLABLE:NONE END-OPEN
      ch REL-LAST@ ends i VEC:AT !
   loop
   al [type] chain ALLOC:NEW {: chain:^ :}
   ch chain CHAIN-REL ! ends chain CHAIN-ENDS ! chain ;

\ Appends `, x`, presented column k, with no comma before column 0.
: +COLUMN-AT ( ^plan ^rel ^VEC:vector<binding> n bool -- )
   {: plan out:^ cs:^ k:n named:bool :}
   k 0<> if out s" ," +SQL then
   cs k VEC:AT {: c:^ :} plan out c c BINDING-SHAPE @ named +COLUMN-AS ;

: COLUMN-LAST ( ^chain n -- nullable<piece> )
   {: c:^ k:n :} c CHAIN-ENDS @ k VEC:AT @ ;

: COLUMN-FIRST ( ^chain n -- nullable<piece> )
   {: c:^ k:n :}
   k 0= if c CHAIN-REL @ REL-FIRST@ exit then
   c k 1- COLUMN-LAST MATCH nullable
      none OF NULLABLE:NONE ENDOF
      some OF PIECE-NEXT @ ENDOF
   ;MATCH ;

\ The bytes of the chain's columns k up to j.
: RUN-BYTES ( ^chain n n -- n )
   {: c:^ k:n j:n :}
   c j 1- COLUMN-LAST {: last :}
   0 c k COLUMN-FIRST begin
      MATCH nullable
         none OF NULLABLE:NONE false ENDOF
         some OF {: p:^ :} p PIECE-TEXT @ STR:LEN +
            p NULLABLE:SOME last = if NULLABLE:NONE false
            else p PIECE-NEXT @ true then
         ENDOF
      ;MATCH
   while repeat drop ;

\ The first of the columns cs from k on that bindings bs bind, else
\ their count.
: RUN-END ( ^VEC:vector<binding> ^VEC:vector<binding> n -- n )
   {: bs:^ cs:^ k:n :}
   cs VEC:COUNT k ?do
      bs cs i VEC:AT BINDING-VAR @ FIND-VAR -1 > if i unloop exit then
   loop cs VEC:COUNT ;

\ Appends presented columns k up to j, none of which the branch binds: a
\ view of their NULL chain pieces if longer than its rel, tail and piece.
: +RUN ( ^plan ^rel ^VEC:vector<binding> ^chain n n -- )
   {: plan out:^ cs:^ ch:^ k:n j:n :}
   ch k j RUN-BYTES
   [type] rel width>n [type] tail width>n + [type] piece width>n + > if
      out ch CHAIN-REL @ ch k COLUMN-FIRST ch j 1- COLUMN-LAST 0
      NULLABLE:NONE +SPAN exit
   then
   j k ?do plan out cs i false +COLUMN-AT loop ;

\ Appends the columns of u, branch b presented, from k on, and answers the
\ NULL chain: ch, else made on the first column a later b binds none of.
: +PRESENTED-LIST ( ^plan ^rel ^relation ^relation n bool ^chain
      -- ^chain )
   {: plan out:^ b:^ u:^ from:n first:bool ch:^ :}
   b RELATION-BINDINGS @ {: bs:^ :}
   u RELATION-BINDINGS @ {: cs:^ :}
   ch from begin dup cs VEC:COUNT < while
      {: c:^ k:n :}
      first if k else bs cs k RUN-END then {: j:n :}
      j k = if plan out cs k first +COLUMN-AT c k 1+
      else
         c NULL-PTR = if plan out cs NULL-CHAIN else c then {: nc:^ :}
         plan out cs nc k j +RUN nc j
      then
   repeat drop ;

\ Appends what follows a branch's cols columns: x as rn unless empty, then
\ u's FROM and WHERE; where ok, a one-item FROM's WHERE is the column ok. A
\ join's WHERE may hold its condition: it stays, ok true as with no WHERE.
: +TAIL ( ^plan ^rel ^relation n str bool bool -- )
   {: plan out:^ u:^ cols:n x:str ok:bool first:bool :}
   x STR:LEN 0<> if
      cols 0<> if out s" ," +SQL then
      out s"  " +SQL out x +SQL first if out s"  AS rn" +SQL then
   then
   ok if
      cols 0<> x STR:LEN 0<> or if out s" ," +SQL then
      u RELATION-JOINED? u RELATION-WHERE @ CLAUSE-EMPTY? or if
         out s"  true" +SQL first if out s"  AS ok" +SQL then
         plan out u +FROM-WHERE exit
      then
      out s"  (" +SQL plan out u RELATION-WHERE @ +CLAUSE
      out s" )" +SQL first if out s"  AS ok" +SQL then
      out u RELATION-FROM @ +FROM-OF
   else plan out u +FROM-WHERE then ;

\ The entries of a branch's list: u's columns, rn where x is not empty, ok
\ where ok holds.
: BRANCH-WIDTH ( ^relation str bool -- n )
   {: u:^ x:str ok:bool :}
   u RELATION-BINDINGS @ SQL-WIDTH
   x STR:LEN 0<> if 1+ then ok if 1+ then ;

\ Appends branch k of a union: `SELECT <cols> FROM ... WHERE ...` of r as
\ cols presents it, x as rn unless empty, the WHERE as ok where ok holds;
\ answers the NULL chain.
: +BRANCH ( ^plan ^rel ^relation ^VEC:vector<binding> str bool n ^chain
      -- ^chain )
   {: plan out:^ r:^ cols:^ x:str ok:bool k:n ch:^ :}
   k 0<> if out s"  UNION ALL " +TEXT then
   plan WORK-ARENA {: work:^ :}
   work ARENA:MARK {: mark:n :}
   plan r cols PRESENTED {: u:^ :}
   k 0= if plan u x ok BRANCH-WIDTH CHECK-WIDTH then
   out s" SELECT" +SQL
   plan out r u 0 k 0= ch +PRESENTED-LIST {: nc:^ :}
   plan out u cols VEC:COUNT x ok k 0= +TAIL
   work mark ARENA:CUT nc ;

\ Appends `SELECT alias.*, <cols> FROM ... WHERE ...`: the CTE's width SQL
\ columns, then arm a's as cols presents them; answers the NULL chain.
: +ARM ( ^plan ^rel ^relation str n ^VEC:vector<binding> bool ^chain
      -- ^chain )
   {: plan out:^ a:^ alias:str width:n cols:^ first:bool ch:^ :}
   plan WORK-ARENA {: work:^ :}
   work ARENA:MARK {: mark:n :}
   plan a cols PRESENTED {: u:^ :}
   u RELATION-BINDINGS @ {: bs:^ :}
   plan width bs SQL-WIDTH + CHECK-WIDTH
   out s" SELECT " +SQL out alias +SQL out s" .*" +SQL
   bs VEC:COUNT 0<> if
      out s" ," +SQL
      bs 0 VEC:AT {: b:^ :} plan out b b BINDING-SHAPE @ first +COLUMN-AS
   then
   plan out a u 1 first ch +PRESENTED-LIST {: nc:^ :}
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
      plan out vs i VEC:AT +PART-VALUES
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
: +VALUES-NAMES ( ^plan ^rel str ^VEC:vector<binding> bool -- )
   {: plan out:^ x:str cols:^ ok:bool :}
   plan cols SQL-WIDTH ok if 1+ then CHECK-WIDTH
   out s"  AS " +TEXT out x +TEXT out s" (" +SQL
   ok if out s" ok" +SQL then
   cols VEC:COUNT 0 ?do
      i 0<> ok or if out s" , " +SQL then
      out s" " cols i VEC:AT +COLUMN-NAMES
   loop out s" )" +SQL ;

\ Appends the branches as the union of columns cols presents them, each
\ WHERE a column ok where ok holds.
: +UNION-ALL ( ^plan ^rel ^VEC:vector<relation> ^VEC:vector<binding> bool
      -- )
   {: plan out:^ branches:^ cols:^ ok:bool :}
   NULL-PTR branches VEC:COUNT 0 ?do
      {: ch:^ :} plan out branches i VEC:AT cols s" " ok i ch +BRANCH
   loop drop ;

\ Appends the branches as one UNION ALL derived table of columns cols, as
\ +UNION-ALL writes them.
: +UNION-TEXT ( ^plan ^rel ^VEC:vector<relation> ^VEC:vector<binding>
      bool -- )
   {: plan out:^ branches:^ cols:^ ok:bool :}
   out s" (" +TEXT plan out branches cols ok +UNION-ALL out s" )" +TEXT ;

\ The solutions of columns bs over from under where, none for no
\ conditions, as a derived table, and its columns. Each binding has its own
\ column, even one reading the column another reads, as two variables bound
\ to one column of one row do: its callers read each column by its var.
: DERIVED-TABLE ( ^plan ^rel nullable<clause> ^VEC:vector<binding>
      -- ^rel ^VEC:vector<binding> )
   {: plan from:^ where:nullable<clause> bs:^ :}
   plan NEW-SQL {: out:^ :}
   out s" (" +TEXT plan out bs true +SELECT-COLUMNS out from +FROM-OF
   where MATCH nullable
      none OF ENDOF
      some OF {: w:^ :} plan out w +WHERE ENDOF
   ;MATCH
   out s" )" +TEXT out bs ;

\ The relation as a derived table, and its columns.
: SUBSELECT ( ^plan ^relation -- ^rel ^VEC:vector<binding> )
   {: plan r:^ :}
   plan r RELATION-FROM @ r RELATION-WHERE @ NULLABLE:SOME
   r RELATION-BINDINGS @ DERIVED-TABLE ;

\ Appends derived table t under the alias to from.
: +AS-OF ( ^rel ^rel str -- )
   {: t:^ from:^ alias:str :}
   from t +REL from s"  AS " +TEXT from alias +TEXT ;

\ Appends the derived table under a new alias to from; answers the alias.
: +AS ( ^plan ^rel ^rel -- str )
   {: plan t:^ from:^ :}
   plan NEXT-ALIAS {: alias:str :} t from alias +AS-OF alias ;

\ b binds column c of the table under alias, or its parts, set after the term so
\ it counts c's copies once; it keeps c's SubPlan mark and record. own: in place.
: COLUMN-FROM ( ^plan ^binding str ^binding bool -- )
   {: plan b:^ alias:str c:^ own:bool :}
   c BINDING-VAR @ {: var:n :}
   c BINDING-ALWAYS? {: always:bool :} c COPIED {: copied:n :}
   c BINDING-RAISES? {: raises:bool :} c BINDING-SCREEN @ {: rec:n :}
   c BINDING-SQL @ SUBPLAN? {: kept:bool :}
   c BINDING-DATA @ {: data :} c BINDING-ALIAS @ {: was:str :}
   var >U32 b BINDING-VAR ! always b BINDING-ALWAYS! b c <> if b c TAKE then
   plan b alias own COLUMN-READ  raises b BINDING-RAISES!
   rec >U16 b BINDING-SCREEN !
   \ Only the first table c is read under selects c's key columns.
   data NULLABLE:SOME? was STR:LEN 0= and if
      data b BINDING-DATA ! alias b BINDING-ALIAS !
   then
   copied b BINDING-SQL @ REL-COPIES!
   kept if b BINDING-SQL @ +SUBPLAN then
   copied b BINDING-SPREAD @ SET-PART-COPIES ;

: SET-COLUMN ( ^plan ^binding str ^binding -- ) false COLUMN-FROM ;

\ b, owning its spread, binds its own column under alias.
: SET-OWN-COLUMN ( ^plan ^binding str -- ) over true COLUMN-FROM ;

\ Each binding of cols becomes, in place, its column of the derived table
\ under alias.
: RELABEL ( ^plan str ^VEC:vector<binding> -- )
   {: plan alias:str cols:^ :}
   cols VEC:COUNT 0 ?do
      cols i VEC:AT {: c:^ :} plan c alias c SET-COLUMN
   loop ;

\ Whether b holds sql, spread sp and shape x, which decide the column
\ +COLUMN writes; a copy holds those of the binding it copies.
: COLUMN-OF? ( ^binding ^rel nullable<spread> n -- bool )
   {: b:^ sql:^ sp x:n :}
   b BINDING-SQL @ sql = b BINDING-SPREAD @ sp SAME-SPREAD? and
   b BINDING-SHAPE @ x = and ;

\ Whether binding k of bs holds an earlier binding's column.
: REPEATS? ( ^VEC:vector<binding> n -- bool )
   {: bs:^ k:n :}
   bs k VEC:AT {: b:^ :}
   k 0 ?do
      bs i VEC:AT {: c:^ :}
      b c BINDING-SQL @ c BINDING-SPREAD @ c BINDING-SHAPE @ COLUMN-OF?
      if true unloop exit then
   loop false ;

\ +SELECT-LIST less the columns of the bindings REPEATS? finds; answers
\ its entries.
: +SELECT-ONCE ( ^plan ^rel ^relation -- n )
   {: plan out:^ r:^ :}
   r RELATION-BINDINGS @ {: bs:^ :}
   out s" SELECT" +SQL
   0 bs VEC:COUNT 0 ?do
      bs i REPEATS? 0= if
         i 0<> if out s" ," +SQL then
         bs i VEC:AT {: b:^ :} plan out b b BINDING-SHAPE @ +COLUMN
         b COLUMN-ENTRIES +
      then
   loop dup plan swap CHECK-WIDTH ;

\ RELABEL for a table +SELECT-ONCE wrote: a binding REPEATS? finds takes
\ the column of the earlier binding it repeats.
: RELABEL-ONCE ( ^plan str ^VEC:vector<binding> -- )
   {: plan alias:str cols:^ :}
   cols VEC:COUNT {: n:n :}
   n 0 ?do
      cols i REPEATS? 0= if
         cols i VEC:AT {: c:^ :}
         c BINDING-SQL @ {: sql:^ :} c BINDING-SPREAD @ {: sp :}
         c BINDING-SHAPE @ {: x:n :}
         plan c alias c SET-COLUMN
         n i 1+ ?do
            cols i VEC:AT {: k:^ :} k sql sp x COLUMN-OF? if k c TAKE then
         loop
      then
   loop ;

\ Appends ` x`, where named ` x AS aK`, for each of the plan's aggregates,
\ after a comma where a column precedes it.
: +AGGREGATE-COLUMNS ( ^plan ^rel bool bool -- )
   {: plan out:^ more:bool named:bool :}
   plan PLAN-AGGREGATES @ {: as:^ :}
   as VEC:COUNT 0 ?do
      more i 0<> or if out s" ," +SQL then
      out s"  " +SQL out as i VEC:AT AGGREGATE-CALL-SQL @ +REL
      named if out s"  AS a" +SQL out i +INT then
   loop ;

\ Points the plan's aggregates at their columns under the alias.
: RENAME-AGGREGATES ( ^plan str -- )
   {: plan alias:str :}
   plan PLAN-AGGREGATES @ {: as:^ :}
   as VEC:COUNT 0 ?do
      plan NEW-SQL {: c:^ :}
      c alias +SQL c s" .a" +SQL c i +INT
      c as i VEC:AT AGGREGATE-CALL-SQL !
   loop ;

\ t, a derived table, read through a materialized CTE: PostgreSQL runs it
\ once where it may rerun t per joined row, and copies no column of it.
: THROUGH-CTE ( ^plan ^rel -- ^rel )
   {: plan t:^ :}
   plan NAMING-ALIAS {: name:str :}
   plan NEW-SQL {: out:^ :}
   out s" (WITH " +SQL out name +SQL out s"  AS MATERIALIZED " +SQL out t +REL
   out s"  SELECT * FROM " +SQL out name +SQL out s" )" +SQL out ;

\ The derived table t under the alias, read through one materialized copy.
: GATE-COPY ( ^plan ^rel str -- ^rel )
   {: plan t:^ alias:str :}
   plan t THROUGH-CTE {: out:^ :}
   out s"  AS " +SQL out alias +SQL out ;

\ `(SELECT * FROM item WHERE own)`, with no WHERE where own is empty.
: COPY-BODY ( ^plan ^rel ^clause -- ^rel )
   {: plan item:^ own:^ :}
   plan NEW-SQL {: v:^ :}
   v s" (SELECT * FROM " +SQL v item +REL plan v own +WHERE
   v s" )" +SQL v ;

\ A rel naming a materialized CTE of the statement's WITH whose body is the
\ derived table t; body and name are the statement's, living as long as it.
: ONCE-NAMED ( ^plan ^rel str -- ^rel )
   {: plan t:^ name:str :}
   plan PLAN-STATEMENT @ {: st:^ :}
   st NEW-REL {: body:^ :} body t +REL
   st plan name CTE-AS-MATERIALIZED body +STATEMENT-CTE NAME-REL ;

\ ONCE-NAMED under a new name.
: ONCE-TABLE ( ^plan ^rel -- ^rel ) over NAMING-ALIAS ONCE-NAMED ;

\ Appends `SELECT` r's bindings, each column once, with grouped the plan's
\ aggregates, then r's FROM and WHERE.
: +ROWS ( ^plan ^rel ^relation bool -- )
   {: plan out:^ r:^ grouped:bool :}
   plan out r +SELECT-ONCE {: once:n :}
   grouped if
      plan once plan PLAN-AGGREGATES @ VEC:COUNT + CHECK-WIDTH
      plan out r RELATION-BINDINGS @ VEC:COUNT 0<> true +AGGREGATE-COLUMNS
   then
   plan out r +FROM-WHERE ;

\ r becomes derived table t, as +ROWS writes it, under a new alias, its
\ bindings t's columns copying nothing, with grouped the aggregates; the alias.
: +TABLED ( ^plan ^relation ^rel bool -- str )
   {: plan r:^ t:^ grouped:bool :}
   r RELATION-BINDINGS @ {: cols:^ :}
   plan NEW-SQL {: from:^ :}
   plan t from +AS {: alias:str :}
   plan alias cols RELABEL-ONCE
   cols VEC:COUNT 0 ?do
      cols i VEC:AT {: b:^ :}
      0 b BINDING-SQL @ REL-COPIES! 0 b BINDING-SPREAD @ SET-PART-COPIES
      false b BINDING-RAISES!
   loop
   grouped if plan alias RENAME-AGGREGATES then
   from plan NEW-CLAUSE cols r INIT-RELATION 1 r +TABLES alias ;

\ r becomes a stand, its solutions as one table no condition outside it
\ reaches, with grouped the plan's aggregates; the table's alias.
: AS-STAND ( ^plan ^relation bool -- str )
   {: plan r:^ grouped:bool :}
   plan NEW-SQL {: t:^ :}
   t s" (" +TEXT plan t r grouped +ROWS t s"  OFFSET 0)" +TEXT
   plan r t grouped +TABLED ;

\ r becomes the table of a materialized CTE of its solutions, with grouped
\ the plan's aggregates.
: MATERIALIZED ( ^plan ^relation bool -- )
   {: plan r:^ grouped:bool :}
   plan NEW-SQL {: out:^ :}
   out s" (" +TEXT plan out r grouped +ROWS out s" )" +TEXT
   plan r plan out THROUGH-CTE grouped +TABLED drop ;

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
   plan NEXT-ALIAS {: x:str :} plan from x cols ok +VALUES-NAMES
   ok if
      plan NEW-SQL {: a:^ :} a x +SQL a s" .ok" +SQL plan where a +NAMED
   then
   plan WORK-AL from where plan plan WORK-AL x cols 0 ALIASED-IN
   RELATION-IN {: r:^ :} true r RELATION-JOINED! true r RELATION-PARENS! r ;

\ Appends the derived table under a new alias to from and answers its
\ columns as bindings there.
: +TABLE ( ^plan ^rel ^VEC:vector<binding> ^rel
      -- ^VEC:vector<binding> )
   {: plan t:^ cols:^ from:^ :}
   plan plan t from +AS cols ALIASED ;

\ b's variable may be missing on a row.
: MAY-MISS ( ^binding -- ) false swap BINDING-ALWAYS! ;

\ The list drops its bindings of the variables the scope binds; the
\ others keep their order.
: DROP-MET ( ^plan ^VEC:vector<binding> ^VEC:vector<binding> -- )
   {: plan scope:^ list:^ :}
   list VEC:COUNT 0= if exit then
   plan scope FINDER {: f :}
   0 list VEC:COUNT 0 ?do
      list i VEC:AT {: o:^ :}
      plan f scope o BINDING-VAR @ FIND-BY 0< if
         list over VEC:AT o MOVE-BINDING 1+
      then
   loop list swap VEC:RESIZE-N ;

\ The list keeps only its bindings of the variables the scope binds, in
\ their order.
: KEEP-MET ( ^plan ^VEC:vector<binding> ^VEC:vector<binding> -- )
   {: plan scope:^ list:^ :}
   list VEC:COUNT 0= if exit then
   plan scope FINDER {: f :}
   0 list VEC:COUNT 0 ?do
      list i VEC:AT {: o:^ :}
      plan f scope o BINDING-VAR @ FIND-BY -1 > if
         list over VEC:AT o MOVE-BINDING 1+
      then
   loop list swap VEC:RESIZE-N ;

\ The list's bindings move up behind copies of the scope's.
: SCOPE-FIRST ( ^VEC:vector<binding> ^VEC:vector<binding> -- )
   {: scope:^ list:^ :}
   scope VEC:COUNT {: s:n :} list VEC:COUNT {: m:n :}
   list s m + VEC:RESIZE-N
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
      plan scope list where NULLABLE:SOME true MEET-ALL exit
   then
   plan scope FINDER {: f :}
   0 list VEC:COUNT 0 ?do
      list i VEC:AT {: o:^ :}
      plan f scope o BINDING-VAR @ FIND-BY {: k:n :}
      k -1 > if
         plan scope o k where NULLABLE:SOME true MEET-AT
      else o MAY-MISS list over VEC:AT o MOVE-BINDING 1+ then
   loop list swap VEC:RESIZE-N scope list SCOPE-FIRST
   list r RELATION-BINDINGS ! ;

\ The SELECT of a lateral table of the bindings' values, open for its
\ caller to close, and its entries.
: LATERAL-SELECT ( ^plan ^VEC:vector<^binding> -- ^rel n )
   {: plan list:^ :}
   0 list VEC:COUNT 0 ?do list i VEC:AT @ COLUMN-ENTRIES + loop
   {: n:n :} plan n CHECK-WIDTH
   plan NEW-SQL {: t:^ :}
   t s" (SELECT" +SQL
   list VEC:COUNT 0 ?do
      i 0<> if t s" ," +SQL then
      list i VEC:AT @ {: b:^ :} plan t b b BINDING-SHAPE @ +COLUMN
   loop t n ;

\ r's FROM gains t, LATERAL-SELECT of the bindings closed, under the alias,
\ and each binding becomes its column; the first n own their spreads.
: +LATERAL-SELECT ( ^plan ^relation ^VEC:vector<^binding> n ^rel str -- )
   {: plan r:^ list:^ n:n t:^ alias:str :}
   r s"  CROSS JOIN LATERAL " +JOIN 1 r +TABLES
   t r RELATION-FROM @ alias +AS-OF
   list VEC:COUNT 0 ?do
      list i VEC:AT @ {: b:^ :}
      i n < if plan b alias SET-OWN-COLUMN else plan b alias b SET-COLUMN then
   loop ;

\ r's FROM gains a lateral table of the bindings' values, its SELECT closed
\ by end, and each binding becomes its column under the alias.
: +LATERAL-COLUMNS ( ^plan ^relation ^VEC:vector<^binding> str str -- )
   {: plan r:^ list:^ end:str alias:str :}
   plan list LATERAL-SELECT drop {: t:^ :} t end +SQL
   plan r list 0 t alias +LATERAL-SELECT ;

\ Each merged value of the list becomes a column on r's FROM, which its
\ reads do not copy: OFFSET 0 keeps PostgreSQL from pulling the lateral up.
: NAME-MERGES ( ^plan ^relation ^VEC:vector<^binding> -- )
   {: plan r:^ list:^ :}
   list VEC:COUNT 0= if exit then
   plan r list s"  OFFSET 0)" plan NAMING-ALIAS +LATERAL-COLUMNS
   list VEC:COUNT 0 ?do
      list i VEC:AT @ {: b:^ :}
      0 b BINDING-SQL @ REL-COPIES!  false b BINDING-RAISES!
   loop ;

\ The merged bindings of bs that a meeting with cols merges again, in the
\ work arena; optional: cols may be missing.
: MERGED-AGAIN ( ^plan ^VEC:vector<binding> ^VEC:vector<binding> bool
      -- ^VEC:vector<^binding> )
   {: plan bs:^ cols:^ optional:bool :}
   plan WORK-AL 0 [type] ^binding VEC:NEW {: list:^ :}
   bs VEC:COUNT 0 ?do
      bs i VEC:AT {: b:^ :}
      b BINDING-MERGED? if
         cols b BINDING-VAR @ FIND-VAR {: k:n :}
         k -1 > if
            cols k VEC:AT BINDING-ALWAYS? 0= optional or
            if b list VEC:PUSH ! then
         then
      then
   loop list ;

\ Names r's values that a meeting with cols merges again.
: NAME-MET ( ^plan ^relation ^VEC:vector<binding> bool -- )
   {: plan r:^ cols:^ optional:bool :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan r  plan r RELATION-BINDINGS @ cols optional MERGED-AGAIN  NAME-MERGES
   work mark ARENA:CUT ;

\ How many columns of cols an index serves that ix marks and the table binds
\ always the list bs (f its FINDER) binds maybe: the most gates the table can
\ have.
: MAYBE-INDEXED ( ^plan ^VEC:vector<binding> nullable<finder>
      ^VEC:vector<binding> ^VEC:vector<bool> -- n )
   {: plan bs:^ f cols:^ ix:^ :}
   0 cols VEC:COUNT 0 ?do
      ix i VEC:AT @ cols i VEC:AT INDEX-SERVES? and if
         cols i VEC:AT {: o:^ :}
         plan f bs o BINDING-VAR @ FIND-BY {: k:n :}
         k -1 > o BINDING-ALWAYS? and if
            bs k VEC:AT BINDING-ALWAYS? 0= if 1+ then
         then
      then
   loop ;

\ Whether cols, read reads times, may be gated against the bindings bs: not
\ in an ungated compile, without a maybe column, or past MOST in copies.
: TABLE-GATED? ( ^plan ^VEC:vector<binding> ^VEC:vector<binding> n
      ^VEC:vector<bool> -- bool )
   {: plan cols:^ bs:^ reads:n ix:^ :}
   reads 0= if false exit then
   plan PLAN-GATING @ GATING-UNGATED GATING-EQ if false exit then
   cols VEC:COUNT 0= if false exit then
   plan bs plan bs FINDER cols ix MAYBE-INDEXED {: most:n :}
   most 0<> plan PLAN-READS @ reads most * + MOST <= and ;

\ The gates of cols under the alias against the bindings bs, their meetings
\ in strict and met; none where TABLE-GATED? did not hold.
: TABLE-GATES ( ^plan str ^VEC:vector<binding> ^VEC:vector<binding> bool
      ^VEC:vector<bool> ^clause ^VEC:vector<bool> -- ^VEC:vector<gate> )
   {: plan alias:str cols:^ bs:^ gated:bool ix:^ strict:^ met:^ :}
   plan WORK-AL 0 [type] gate VEC:NEW {: gates:^ :}
   gated 0= if gates exit then
   plan bs FINDER {: f :}
   plan PLAN-COLUMN @ {: b:^ :}
   cols VEC:COUNT 0 ?do
      plan f bs cols i VEC:AT BINDING-VAR @ FIND-BY {: k:n :}
      ix i VEC:AT @ k -1 > and cols i VEC:AT INDEX-SERVES? and if
         plan b alias cols i VEC:AT SET-COLUMN
         plan bs k VEC:AT b strict gates INSIDE
      else false then met VEC:PUSH !
   loop
   gates VEC:COUNT 0= if met 0 VEC:RESIZE then gates ;

\ Each maybe value of r that a gate of cols, those ix marks, writes in its
\ branches where TABLE-GATED? held becomes a stand first.
: GATE-STANDS ( ^plan ^relation ^VEC:vector<binding> ^VEC:vector<bool> bool
      -- )
   {: plan r:^ cols:^ ix:^ gated:bool :}
   gated 0= if exit then
   r RELATION-BINDINGS @ {: bs:^ :}
   cols VEC:COUNT 0 ?do
      cols i VEC:AT {: c:^ :}
      bs c BINDING-VAR @ FIND-VAR {: k:n :}
      k -1 > ix i VEC:AT @ and if
         bs k VEC:AT {: s:^ :}
         plan s c GATE-MEETING NULLABLE:SOME? if plan r s +VALUE-STAND then
      then
   loop ;

\ The scope's bindings, and held's after them in a list of the work arena.
: GATED-BY ( ^plan ^VEC:vector<binding> nullable<VEC:vector<binding>>
      -- ^VEC:vector<binding> )
   {: plan scope:^ held :}
   held MATCH nullable
      none OF scope exit ENDOF
      some OF ENDOF
   ;MATCH {: hs:^ :}
   plan WORK-AL scope VEC:COUNT hs VEC:COUNT + BINDINGS-IN {: bs:^ :}
   scope VEC:COUNT 0 ?do scope i VEC:AT bs COPY-BINDING loop
   hs VEC:COUNT 0 ?do hs i VEC:AT bs COPY-BINDING loop bs ;

\ Whether held binds the variable.
: IN-HELD? ( nullable<VEC:vector<binding>> n -- bool )
   {: held var:n :}
   held MATCH nullable
      none OF false ENDOF
      some OF var FIND-VAR -1 > ENDOF
   ;MATCH ;

\ Marks each of cols, in the work arena; NULL-PTR where reads is 0.
: ALL-INDEXED ( ^plan ^VEC:vector<binding> n -- ^VEC:vector<bool> )
   {: plan cols:^ reads:n :}
   reads 0= if NULL-PTR exit then
   plan WORK-AL cols VEC:COUNT [type] bool VEC:NEW-N {: ix:^ :}
   cols VEC:COUNT 0 ?do true ix i VEC:AT ! loop ix ;

\ Whether the list binds variable n always.
: BINDS-ALWAYS? ( ^plan ^VEC:vector<binding> n -- bool )
   {: plan bs:^ var:n :}
   plan bs var FIND-PLACE {: k:n :}
   k 0< if false exit then bs k VEC:AT BINDING-ALWAYS? ;

\ Whether the node is a variable bs binds always.
: BINDS-NODE? ( ^plan ^VEC:vector<binding> n -- bool )
   {: plan bs:^ node:n :}
   plan node FOUND-VAR {: var:n :}
   var 0< if false exit then
   plan bs var BINDS-ALWAYS? ;

\ Whether each variable at or below node n is one bs binds always or, names
\ given, one whose byte is 0 or a blank node, its EXISTS group's own.
: ALL-BOUND? ( ^plan ^VEC:vector<binding> ^u8 n -- bool )
   {: plan bs:^ names:^ top:n :}
   plan TREE {: state :}
   top begin dup 0<> while
      {: node:n :}
      state node VARIABLE? if
         names NULL-PTR = if false
         else state node NODE-K N-BNODE = if true
         else names state node NODE-VALUE@ + c@ 0= then then
         0= if plan bs node BINDS-NODE? 0= if false exit then then
      then
      state node NODE-PARTS {: one:n two:n three:n next:n :}
      plan bs names one RECURSE 0= if false exit then
      plan bs names two RECURSE 0= if false exit then
      plan bs names three RECURSE 0= if false exit then
      next
   repeat drop true ;

\ Whether filter f applied now, over bs, keeps the rows it keeps at the end:
\ each variable keeps its value, or stays unbound, through the items after.
: EARLY-OVER? ( ^plan ^VEC:vector<binding> ^u8 n -- bool )
   {: plan bs:^ names:^ f:n :}
   plan TREE {: state :}
   state f NODE-A@ {: x:n :}
   state x VOLATILE? 0= plan bs names x ALL-BOUND? and ;

\ Whether node e is a variable a column of cols an index serves binds.
: INDEXED-VAR? ( ^plan ^VEC:vector<binding> n -- bool )
   {: plan cols:^ e:n :}
   plan e FOUND-VAR {: var:n :}
   var 0< if false exit then
   cols var FIND-VAR {: k:n :}
   k 0< if false exit then
   cols k VEC:AT INDEX-SERVES? ;

: OK-TEST ( ^plan str -- ^rel )
   {: plan alias:str :}
   plan NEW-SQL {: ok:^ :} ok alias +SQL ok s" .ok" +SQL ok ;

\ Whether the layer binds the variable of one of cols.
: LAYER-BINDS? ( ^plan nullable<layer> ^VEC:vector<binding> -- bool )
   {: plan layer cols:^ :}
   cols VEC:COUNT 0 ?do
      plan layer cols i VEC:AT BINDING-VAR @ BOUND-IN
      NULLABLE:SOME? if true unloop exit then
   loop false ;

\ Whether the substitution binds the variable of one of cols.
: OUTER-BINDS? ( ^plan ^VEC:vector<binding> -- bool )
   {: plan cols:^ :} plan plan PLAN-OUTER @ cols LAYER-BINDS? ;

\ Whether the innermost EXISTS's substitution binds the variable of one of
\ cols; false outside an EXISTS.
: PUSHED-BINDS? ( ^plan ^VEC:vector<binding> -- bool )
   {: plan cols:^ :} plan plan PLAN-PUSHED @ cols LAYER-BINDS? ;

\ t under alias at into's end between the slots of record at, -1 opening
\ one, its WITH written at once where now; meets ORed in. Answers the record.
: +SCREENED ( ^plan ^rel ^rel str n bool bool -- n )
   {: plan t:^ into:^ alias:str at:n meets:bool now:bool :}
   at 0< if plan OPEN-SCREEN else at then {: k:n :}
   plan PLAN-SCREENS @ k VEC:AT {: s:^ :}
   s SCREEN-MEETS @ meets or s SCREEN-MEETS !
   plan into +SCREEN-SLOT s SCREEN-HEAD !  into t +REL
   plan into +SCREEN-SLOT s SCREEN-TAIL !
   plan TREE s"  AS " alias JOIN$ {: as:str :}
   plan k s" (WITH t0 AS (SELECT 1) SELECT * FROM "
   plan TREE as s" )" JOIN$ SCREEN-TEXTS
   now if plan k FILL-SCREEN then k ;

\ +SCREENED into a new rel; answers it and the record.
: SCREENED ( ^plan ^rel str n bool bool -- ^rel n )
   {: plan t:^ alias:str at:n meets:bool now:bool :}
   plan NEW-SQL {: out:^ :}
   plan t out alias at meets now +SCREENED out swap ;

\ t past OFFSET 0, testing its ok inside where ok: PostgreSQL neither pulls it
\ up nor pushes in a FILTER, which in arms an index reads only cuts estimates;
\ meets: t meets the row.
: FENCED ( ^plan ^rel str bool bool -- ^rel )
   {: plan t:^ alias:str ok:bool meets:bool :}
   plan meets SCREEN-WRITTEN
   plan NEW-SQL {: out:^ :}
   out s" (SELECT * FROM " +SQL t out alias +AS-OF
   plan NEW-CLAUSE {: where:^ :}
   ok if plan where plan alias OK-TEST +NAMED then
   plan out where +WHERE
   out s"  OFFSET 0)" +SQL out ;

: WHERE-WRAPPED ( ^plan ^rel ^rel ^clause bool -- ^rel )
   {: plan t:^ from:^ where:^ fenced:bool :}
   where CLAUSE-EMPTY? if t exit then
   plan NEW-SQL {: out:^ :}
   out s" (SELECT * FROM " +TEXT out from +REL plan out where +WHERE
   fenced if out s"  OFFSET 0" +TEXT then out s" )" +TEXT out ;

\ t met inside by the scope's always binding of each of cols ix marks, which
\ filters t's answer as SPARQL's join does whatever its body holds; in marks
\ those met. Where nests, t's body holds a sub-SELECT: pulled up, the nest's
\ levels flatten into one join PostgreSQL plans, past join_collapse_limit,
\ apart from the bound value, so OFFSET 0 keeps t a subquery that reads it as
\ a parameter. A body holding none is left to be pulled up, its tables joined
\ in the query's own join search.
: BOUND-INSIDE ( ^plan ^rel ^VEC:vector<binding> ^VEC:vector<binding>
      ^VEC:vector<bool> ^VEC:vector<bool> bool -- ^rel )
   {: plan t:^ cols:^ scope:^ ix:^ in:^ nests:bool :}
   ix NULL-PTR = if t exit then
   plan scope FINDER {: f :}
   false cols VEC:COUNT 0 ?do
      plan f scope cols i VEC:AT BINDING-VAR @ FIND-BY {: k:n :}
      ix i VEC:AT @ k -1 > and if scope k VEC:AT BINDING-ALWAYS? else false then
      dup in VEC:PUSH ! or
   loop 0= if t exit then
   plan NEW-SQL {: from:^ :} plan NEW-CLAUSE {: where:^ :}
   plan t cols from +TABLE {: occs:^ :}
   cols VEC:COUNT 0 ?do
      in i VEC:AT @ if
         plan scope plan f scope cols i VEC:AT BINDING-VAR @ FIND-BY VEC:AT
         occs i VEC:AT where +MEETS drop
      then
   loop plan t from where nests WHERE-WRAPPED ;

\ JOIN-TABLE's join of t into r, gated against held, testing t's ok where ok;
\ many: 2+ arms; probed: its arms read by index; screen: t's record, else -1.
: JOIN-LATERAL ( ^plan ^rel bool ^VEC:vector<binding> n ^relation n
      ^VEC:vector<bool> nullable<layer> nullable<VEC:vector<binding>> bool bool
      bool bool bool bool bool n -- str )
   {: plan t:^ once:bool cols:^ n:n r:^ reads:n ix:^ met held outer:bool
      many:bool ok:bool select:bool nests:bool probed:bool pushes:bool
      screen:n :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   \ A CTE's name comes before every alias its join takes.
   once if plan NAMING-ALIAS else s" " then {: name:str :}
   r RELATION-BINDINGS @ {: scope:^ :}
   r RELATION-WHERE @ {: where:^ :}
   plan scope cols SETTLED {: done :}
   plan r cols false NAME-MET
   plan NEXT-ALIAS {: alias:str :}
   plan plan WORK-AL CLAUSE-IN {: strict:^ :}
   plan WORK-AL 0 [type] bool VEC:NEW {: gated:^ :}
   plan WORK-AL 0 [type] bool VEC:NEW {: inside:^ :}
   \ Where held is some, GATED-BY copies the scope's bindings, which a stand
   \ then rewrites: TABLE-GATES reads a list made after the stands.
   plan cols plan scope held GATED-BY reads ix TABLE-GATED? {: gating:bool :}
   plan r cols ix gating GATE-STANDS
   plan alias cols plan scope held GATED-BY gating ix strict gated TABLE-GATES
   {: gates:^ :}
   gates VEC:COUNT 0= many and probed and pushes and {: fenced:bool :}
   plan cols PUSHED-BINDS? {: meets:bool :}
   \ Each branch leaves under its table the union record its columns read,
   \ else -1.
   gates VEC:COUNT 0= if
      fenced if -1 plan t alias ok meets FENCED
      else many if plan t alias screen meets probed SCREENED swap
      else -1 t then then
      {: f:^ :}
      select if plan f cols scope ix inside nests BOUND-INSIDE else f then
      {: g:^ :}
      once if plan g name ONCE-NAMED else g then {: from:^ :}
      r met NULLABLE:SOME? g f <> or
      if s"  CROSS JOIN LATERAL " else s"  CROSS JOIN " then
      +JOIN n r +TABLES  from r RELATION-FROM @ alias +AS-OF
      g f <>
   else
      \ +GATED writes the table once more for each gate.
      plan reads gates VEC:COUNT * COUNT-READS
      r s"  CROSS JOIN LATERAL " +JOIN 1 r +TABLES
      plan NEW-SQL {: x:^ :}  t x alias +AS-OF
      plan t alias GATE-COPY {: last:^ :}
      plan r RELATION-FROM @ x last alias strict gates meets +GATED
      plan where strict +READS
      false
   then {: rec:n wrapped:bool :}
   plan PLAN-COLUMN @ {: b:^ :}
   cols VEC:COUNT 0<> if plan scope FINDER else NULLABLE:NONE then {: f :}
   cols VEC:COUNT 0 ?do
      cols i VEC:AT {: c:^ :}
      plan b alias c SET-COLUMN
      \ once, and a gate's kept rows, read a materialized CTE no `=` enters.
      once gates VEC:COUNT 0<> or if false b BINDING-INDEXED! then
      rec -1 > if plan b rec RECORD-COLUMN then
      \ OFFSET 0 keeps the table whole: b reads no union.
      fenced select nests and wrapped and or {: kept:bool :}
      kept if 1 >U16 b BINDING-SCREEN ! then
      kept b BINDING-FENCED? or b BINDING-FENCED!
      c BINDING-VAR @ {: var:n :}
      plan f scope var FIND-BY {: k:n :}
      i gated VEC:COUNT < if gated i VEC:AT @ else false then
      i inside VEC:COUNT < if inside i VEC:AT @ else false then
      {: g:bool in:bool :}
      k 0< outer held var IN-HELD? g 0= and or and if
         plan b where reads 0<> if ix i VEC:AT @ else false then
         b INDEX-SERVES? and +OUTER
      then
      g met MATCH nullable
         none OF false ENDOF
         some OF LAYER-BINDINGS @ var FIND-VAR -1 > ENDOF
      ;MATCH or in or if NULLABLE:NONE else where NULLABLE:SOME then {: w :}
      plan scope b k w false MEET-AT
   loop plan r done FORGET-ALL
   ok fenced 0= and if plan where plan alias OK-TEST +NAMED then
   work mark ARENA:CUT alias ;

\ Joins t, which brings n tables ungated, into r under the alias it answers,
\ less what it SETTLED, through TABLE-GATES of ix, else a CTE where once; the
\ item's stay for late folds.
: JOIN-TABLE ( ^plan ^rel bool ^VEC:vector<binding> n ^relation n
      ^VEC:vector<bool> -- str )
   NULLABLE:NONE NULLABLE:NONE false false false false false false false -1
   JOIN-LATERAL ;

\ The derived table's rows whose columns meet the substitution; t itself
\ where the substitution binds no column's variable, so +OUTER meets none.
: SUBSTITUTED ( ^plan ^rel ^VEC:vector<binding> -- ^rel )
   {: plan t:^ cols:^ :}
   plan cols OUTER-BINDS? 0= if t exit then
   plan NEW-SQL {: from:^ :} plan NEW-CLAUSE {: where:^ :}
   plan t cols from +TABLE {: occs:^ :}
   occs VEC:COUNT 0 ?do plan occs i VEC:AT where false +OUTER loop
   plan t from where false WHERE-WRAPPED ;

\ Appends key b's value, facing o: by +NATIVE-OF where o is native and b
\ generic, else as it is.
: +MEMBER-KEY ( ^plan ^rel ^binding ^binding -- )
   {: plan v:^ b:^ o:^ :}
   plan b o MEET-FORM MATCH meet-case
      none OF ENDOF
      one OF ENDOF
      keyed OF 2drop 2drop ENDOF
      spreads OF 2drop ENDOF
      native OF {: x:^ y:^ :}
         b y = if plan v x BINDING-SHAPE @ b +NATIVE-OF exit then
      ENDOF
      plain OF 2drop ENDOF
   ;MATCH v b +BINDING ;

\ Appends, comma-separated, the keys of a table's aliased columns gs, those
\ r's bindings bs bind: r's values, or with own gs's.
: +MEMBER-KEYS ( ^plan ^rel ^VEC:vector<binding> ^VEC:vector<binding> bool
      -- )
   {: plan v:^ bs:^ gs:^ own:bool :}
   0 gs VEC:COUNT 0 ?do
      gs i VEC:AT {: o:^ :}
      bs o BINDING-VAR @ FIND-VAR {: k:n :}
      k -1 > if
         dup 0<> if v s" , " +SQL then 1+
         bs k VEC:AT {: b:^ :}
         own if plan v o b +MEMBER-KEY else plan v b o +MEMBER-KEY then
      then
   loop plan swap CHECK-WIDTH ;

\ Adds to r's WHERE `(keys) IN body IS TRUE`, the keys +MEMBER-KEYS writes.
: +KEYS-IN ( ^plan ^VEC:vector<binding> ^VEC:vector<binding> ^rel
      ^relation -- )
   {: plan bs:^ gs:^ body:^ r:^ :}
   plan NEW-SQL {: v:^ :}
   v s" (" +SQL plan v bs gs false +MEMBER-KEYS v s" ) IN " +SQL
   v body +REL v s"  IS TRUE" +SQL plan r RELATION-WHERE @ v +CONDITION ;

\ Whether each key's pair, r's binding in bs and a table's column in gs,
\ meets as two values.
: KEYS-PLAIN? ( ^plan ^VEC:vector<binding> ^VEC:vector<binding> -- bool )
   {: plan bs:^ gs:^ :}
   gs VEC:COUNT 0 ?do
      gs i VEC:AT {: o:^ :}
      bs o BINDING-VAR @ FIND-VAR {: k:n :}
      k -1 > if
         plan bs k VEC:AT o MEET-FORM MATCH meet-case
            none OF false ENDOF
            one OF false ENDOF
            keyed OF 2drop 2drop false ENDOF
            spreads OF 2drop false ENDOF
            native OF 2drop true ENDOF
            plain OF 2drop true ENDOF
         ;MATCH 0= if false unloop exit then
      then
   loop true ;

;package
