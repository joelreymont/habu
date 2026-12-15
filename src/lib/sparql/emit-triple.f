\ A triple's SQL from its live candidates: keys, constants, pair match,
\ slots, columns, readers, the subject's row and one record's relation.
\
\ A pattern's candidates group by the description source they
\ were read from: one group is that
\ source's FROM item, several a UNION ALL of one branch per group, and
\ where a group's candidates read several columns at a slot, a variable
\ binds their COALESCE, a native binding meets it through the columns of
\ its root, and a constant is held by one of them; a guarded entry's
\ column is its value only where its guard is true, so the group stays one
\ FROM item. Where an IN list of untyped constants, or an `=` or sameTerm of
\ one, in a FILTER of the folding group limits such a variable, the read keeps
\ the rows where a column taking a member holds one, under its guard, by its
\ key or by its column and digest IN the members' values, so PostgreSQL finds
\ them by index; none: `false`.
\ PostgreSQL pushes no join condition into a UNION ALL's branches or a
\ materialized CTE. So where a VALUES column without UNDEF is joined around
\ the folding group past a UNION or GRAPH, or beside a triple read as one UNION
\ ALL table, each read that binds its variable always tests it by the join's
\ own comparison: by the terms' keys, else `column = in(term)` for one term,
\ which PostgreSQL merges with the `=` it derives from the join, else
\ `column = ANY(ARRAY(SELECT in(term) FROM set))`, and the same of its digest,
\ set being the one CTE of the column's terms.
\ Where the candidates read one guarded entry alone, its guard is a condition
\ of the WHERE or ON its row is read under and the value is the bare column,
\ whose statistics PostgreSQL then reads.
\ A pattern of one such
\ group whose subject slot is a unique column reads the row an
\ earlier pattern of its subject reads from that source's FROM item by
\ that column.
\
\ A constant object at a column whose `pair` is on column k and a constant IRI
\ at a slot keyed on k are one pair match, `call(k, col) = ANY(call(keys,
\ in(term)))`, in place of the key match and the object's test, so PostgreSQL
\ estimates them from the pair's statistics, not as independent clauses. A
\ variable object its group's FILTER `=`, sameTerm or IN list limits pairs the
\ same way, the arrays of the members the column takes joined by `||`, `false`
\ for none, in place of the key match and that FILTER conjunct. The
\ IRI is the object's triple's predicate, else the first such part of any
\ reader of the row: a reified fact's rdf:predicate pairs its rdf:object.
\ A subject's row of a source
\ with `scope` reads F's rows where c is true, d untested, when the triple
\ that opens it, or a later driver of its run before the first sharing no
\ variable with the bindings so far, of a source with that F, c and d,
\ holds a constant IRI or plain string through a key, a variable its
\ group's keyed IN list, `=` or sameTerm limits there, with its key match, or a
\ constant subject at one column, a subject under an EXISTS that
\ `from` holds it; so PostgreSQL's estimate multiplies
\ in no scope test the constant makes redundant. It does so too when it
\ reads its subject, a variable, at a column that a read of a source with
\ `scope` binds at its subject column in the relation, before it or in a
\ later driver of its run that holds such a key, so the relation tests one
\ scope per subject; a constant subject slot is no subject column. It does so
\ too where one of those triples, or that later driver, matches a type
\ constant by the `carries` key of a slot that reads its own F's subject
\ column or a column its `follows` lists, and where its subject slot
\ `carries` a predicate in a graph and a triple of its run matches a type of
\ that subject by the `carries` key of a slot naming that predicate and graph.
\ A subject's row of a source with `rows` reads F untested when it reads its
\ subject, a variable, at a `unique` column and a triple of its group reads
\ that subject's type, each source of that triple on that F and subject column,
\ without `scope`, its c and `implies` listing the row's c and d: the type's
\ read tests the row. PostgreSQL merges the two reads by the unique column and
\ would count twice the share of a condition both test. The row keeps its tests
\ where a type triple of its subject reads the same `from` and may read this
\ row for its own, and where the type is matched by a `carries` key, as an
\ index of F may then answer them.
\ Any other triple that reads the row reads `from`.
\ The triple that opens a row decides, for each triple that will read it,
\ whether the row's FROM item tests its meetings with the bindings so far: it
\ does where one of them is maybe.
\
\ A row of a `rows` source one of whose readers gives its `indexed` subject
\ slot, else a column its `follows` lists, by a constant, by the members of
\ its group's FILTER or of a VALUES joined around a keyed slot, or by the
\ meeting with a binding of the group that is always bound and by key, where
\ an index serves `=` on the slot, reads F as `LATERAL (SELECT ... FROM F AS
\ u WHERE u.col = keys AND held OFFSET 0)`, held each constant a reader of the
\ row tests by +CONSTANT alone at one column of F, the list carrying out c
\ and d where they are tested, outside with every other test; a rows branch,
\ keyed by a constant or a list alone, reads `LATERAL (SELECT * FROM F AS u
\ WHERE u.col = keys AND held OFFSET 0) AS u` in place of F, its ok column as
\ it is. c may probe each row it reads, so it probes only those the key and
\ held keep. A binding is by key where its values come from such a read, or
\ from the row a read keeps for its subject where that subject's binding is
\ by key. PostgreSQL, planning the key apart from c and d, reads it by index
\ however few rows it estimates c and d keep; LATERAL lets the key name an
\ earlier FROM item's column. The comparison and held stay outside as well,
\ where the read's other words find them.
\
\ A slot with a `lookup` is read through one LEFT JOIN per row and key,
\ appended to the row's FROM the first time a variable or !(...) reads it;
\ a bare or rows branch, which stays one table, reads it by a scalar subquery.
\ A constant matches a keyed slot by its key and a column of `cols` has no
\ `lookup`, so +CONSTANT, the pair match and the words over several columns read
\ no `lookup` and pass NULL-PTR joins.

require src/lib/sparql/store.f
require src/lib/sparql/syntax.f
require src/lib/sparql/lex.f
require src/lib/sparql/iri.f
require src/lib/sparql/expression.f
require src/lib/vector.f
require src/lib/sparql/statement.f
require src/lib/sparql/write.f
require src/lib/sparql/emit-plan.f
require src/lib/sparql/emit-parameter.f
require src/lib/sparql/emit-binding.f
require src/lib/sparql/emit-candidate.f

package SPARQL
private

\ The description source the choice's record was read from.
: ORIGIN ( ^plan ^choice -- ^origin )
   CHOICE-SOURCE @ SOURCE@ SOURCE-ORIGIN @ ;

\ How many description sources the item's live choices read; one source's
\ are consecutive.
: ORIGIN-COUNT ( ^plan ^item -- n )
   {: plan it:^ :}
   it ITEM-CHOICES @ {: cs:^ :}
   0 NULL-PTR cs VEC:COUNT 0 ?do
      cs i VEC:AT {: c:^ :}
      c CHOICE-ALIVE @ if plan c ORIGIN tuck <> if swap 1+ swap then then
   loop drop ;

\ The records of the item's live choices read from description source
\ origin, in its choices' allocator.
: LIVE-OF ( ^plan ^item ^origin -- nullable<VEC:vector<n>> )
   {: plan it:^ origin:^ :}
   it ITEM-CHOICES @ {: cs:^ :}
   cs VEC:ALLOCATOR {: al:^ :}
   INDEXES cs VEC:COUNT 0 ?do
      cs i VEC:AT {: c:^ :}
      c CHOICE-ALIVE @ if
         plan c ORIGIN origin = if
            al swap c CHOICE-SOURCE @ +INDEX-IN
         then
      then
   loop ;

\ Whether a joined item has no live choice.
: DEAD? ( ^VEC:vector<item> -- bool )
   {: items:^ :}
   items VEC:COUNT 0 ?do
      items i VEC:AT {: it:^ :}
      it JOINED-ITEM? it LIVE-COUNT 0= and if true unloop exit then
   loop false ;

\ b's sql reads spread sp, or slot sl under alias; its column has digest d
\ and fragments fr.
: DESCRIBED ( ^binding nullable<spread> nullable<slot> str str str -- )
   {: b:^ sp sl alias:str d:str fr:str :}
   sp b BINDING-SPREAD ! sl b BINDING-SLOT ! alias b BINDING-ALIAS !
   d b BINDING-DIGEST ! fr b BINDING-FRAGMENTS ! ;

\ +MEETS of b and the substitution's u, noting a meet by built terms; indexed,
\ adds its gate, but not in a region's texts, which end before gates are read.
: +OUTER-MEETS ( ^plan ^binding ^binding ^clause bool -- bool )
   {: plan b:^ u:^ where:^ indexed:bool :}
   plan b u MEET-FORM MATCH meet-case
      none OF false ENDOF
      one OF false ENDOF
      keyed OF 2drop 2drop false ENDOF
      spreads OF 2drop false ENDOF
      native OF 2drop false ENDOF
      plain OF {: x:^ y:^ :} x BINDING-SHAPE @ 0< y BINDING-SHAPE @ 0< or ENDOF
   ;MATCH
   plan plan PLAN-PUSHED @ u BINDING-VAR @ BOUND-IN NULLABLE:SOME? and
   if true plan PLAN-TERM-MET ! then
   indexed 0= if plan b u where +MEETS exit then
   plan PLAN-OUTER-GATES @ MATCH nullable
      none OF plan b u where +MEETS exit ENDOF
      some OF ENDOF
   ;MATCH {: gates:^ :}
   plan TEXTS plan PLAN-STATEMENT @ <> if plan b u where +MEETS exit then
   plan b u where u gates +GATE-MEETS ;

\ Binds var into occs, so the group equates its later slots to it, and meets
\ the substitution's binding; answers whether w must test the column for NULL.
: OCCUR ( ^plan ^VEC:vector<binding> n n ^rel str nullable<spread>
      nullable<slot> bool str str str nullable<clause> -- bool )
   {: plan occs:^ var:n shape:n sql:^ t:str sp sl column:bool al:str d:str
      fr:str w:nullable<clause> :}
   plan plan PLAN-OUTER @ var LOOKUP {: o :}
   occs var shape sql t BIND occs LAST {: b:^ :}
   b sp sl al d fr DESCRIBED
   \ A term slot's sql is its literal.
   sl NULLABLE:SOME? shape KNOWN = and b BINDING-LITERAL!
   w MATCH nullable
      none OF false exit ENDOF
      some OF ENDOF
   ;MATCH {: where:^ :}
   o MATCH nullable
      none OF true ENDOF
      some OF {: u:^ :}
         plan var MARK-MEETS
         sl MATCH nullable none OF false ENDOF some OF BARE-INDEXED? ENDOF ;MATCH
         column and {: indexed:bool :} plan b u where indexed +OUTER-MEETS 0=
         plan PLAN-CURSORS @ sql u BINDING-SQL @ REL= 0= and
      ENDOF
   ;MATCH ;

\ Adds to where that b meets the substitution's binding of its variable;
\ indexed: an index serves b's column.
: +OUTER ( ^plan ^binding ^clause bool -- )
   {: plan b:^ where:^ indexed:bool :}
   plan plan PLAN-OUTER @ b BINDING-VAR @ LOOKUP MATCH nullable
      none OF ENDOF
      some OF {: o:^ :}
         plan b BINDING-VAR @ MARK-MEETS
         plan b o where indexed +OUTER-MEETS drop
      ENDOF
   ;MATCH ;

\ Whether the slot is a column keyed on column k.
: KEYED-ON? ( ^slot str -- bool )
   {: sl:^ k:str :}
   sl SLOT-KEY @ MATCH nullable
      none OF false ENDOF
      some OF {: key:^ :} key KEY-COL @ k STR:= ENDOF
   ;MATCH ;

\ Whether slot q has a `pair` on the column slot p is keyed on.
: PAIRED-ON? ( ^slot ^slot -- bool )
   {: p:^ q:^ :}
   q SLOT-PAIR @ MATCH nullable
      none OF false ENDOF
      some OF {: r:^ :} p r PAIR-COL @ KEYED-ON? ENDOF
   ;MATCH ;

\ Appends the keys, an array literal that lasts the plan, cast to its set's
\ type: a parameter where the store sends the set, else `E'<keys>'`.
: +KEYS-ARRAY ( ^plan str ^key ^rel -- )
   {: plan keys:str k:^ where:^ :}
   plan k KEY-SET@ {: set:^ :}
   set KEY-SET-PARAMETERIZED @ if
      where plan k KEY-SET @ KEYS-NODE keys TEXT-PARAMETER +PARAMETER
   else where s" E'" +SQL where keys +ESCAPED where s" '" +SQL then
   where s" ::" +SQL where set KEY-SET-TYPE @ +SQL ;

\ Appends the constant's keys in the key's set.
: +KEY-ARRAY ( ^plan n ^key ^rel -- )
   {: plan node:n k:^ where:^ :}
   plan plan k KEY-SET @ node KEYS-AMONG k where +KEYS-ARRAY ;

\ Appends key k's column under alias `= ANY(<keys>)`, `= (<keys>)[1]` for one
\ key so the planner folds it to a constant; answers the column it matches.
: +KEY-MATCH ( ^plan n ^key str ^rel -- ^rel )
   {: plan node:n k:^ alias:str where:^ :}
   plan NEW-SQL {: col:^ :} plan col k alias +KEY-COL where col +REL
   plan k KEY-SET @ node KEYS-AMONG ONE-ELEMENT?
   {: one:bool :}
   where one if s"  = (" else s"  = ANY(" then +SQL
   plan node k where +KEY-ARRAY
   where one if s" )[1]" else s" )" then +SQL col ;

\ Whether a keyed slot in the shape holds constant c through its key.
: KEY-HOLDS? ( ^plan n n -- bool )
   {: plan shape:n c:n :}
   plan shape plan c NODE-KNOWN HOLDS? ;

\ Whether native binding k holds constant c through its key.
: KEY-FITS? ( ^plan ^binding n -- bool )
   {: plan k:^ c:n :}
   k BINDING-KEY@ NULLABLE:SOME? 0= if false exit then
   plan k BINDING-SHAPE @ c KEY-HOLDS? ;

\ Constant c's keys in key's set, `{}` where KEY-HOLDS? fails.
: CONSTANT-KEYS ( ^plan ^key n n -- str )
   {: plan key:^ shape:n c:n :}
   plan shape c KEY-HOLDS? 0= if s" {}" exit then
   plan key KEY-SET @ c KEYS-AMONG ;

\ The keys of the list's constants, CONSTANT-KEYS each, as one array
\ literal in the syntax arena, and how many: 2 for more than one.
: LIST-KEYS ( ^plan ^key n n -- str n )
   {: plan key:^ shape:n list:n :}
   plan TREE {: state :}
   0 0 list begin dup 0<> while
      {: count:n len:n each:n :}
      plan key shape state each NODE-A@ CONSTANT-KEYS {: t:str :}
      t STR:LEN 1- {: m:n :}  \ its elements and a `,` or `}` after them
      m 1 = if count else count t ONE-ELEMENT? if 1 else 2 then + then
      m 1 = if len else len m + then
      state each NODE-B@
   repeat drop {: count:n len:n :}
   count 0= if s" " 0 exit then
   plan SYNTAX-AL len 1+ ALLOC:BYTES {: out:^ size:n :}
   [char] { out c!
   1 list begin dup 0<> while
      {: at:n each:n :}
      plan key shape state each NODE-A@ CONSTANT-KEYS {: t:str :}
      t STR:LEN 2 - {: m:n :}
      m 0<> at 1 > and if [char] , out at + c! at 1+ else at then {: to:n :}
      t STR:DATA 1+ out to + m BYTE-COPY to m +
      state each NODE-B@
   repeat drop {: at:n :}
   [char] } out at + c!  out size >str count ;

\ Appends that the slot keyed by key in the shape, under alias, is in the
\ list, in +KEY-MATCH's form for the listed keys; `false` for none.
: +KEYED-IN ( ^plan ^key n str n ^rel -- )
   {: plan key:^ shape:n alias:str list:n v:^ :}
   plan key shape list LIST-KEYS {: keys:str count:n :}
   count 0= if v s" false" +SQL exit then
   plan v key alias +KEY-COL
   v count 1 = if s"  = (" else s"  = ANY(" then +SQL
   plan keys key v +KEYS-ARRAY
   v count 1 = if s" )[1]" else s" )" then +SQL ;

\ Appends to where that column slot holds none of !(...)'s IRIs, nothing for
\ none; IS NOT TRUE reads a NULL `in`, a member outside the shape, unmatched.
: +NOT-IN ( ^plan n ^slot str ^joins ^rel -- )
   {: plan node:n sl:^ alias:str j:^ where:^ :}
   plan TREE node NODE-A@ {: list:n :}
   list 0= if exit then
   sl SLOT-KIND {: shape:n t:str :}
   plan shape SHAPE@ SHAPE-IN @ {: f:str :}
   where s" (" +SQL plan where sl alias j +SLOT-SQL where s"  IN (" +SQL
   list begin dup 0<> while
      {: each:n :}
      plan where f plan TREE each NODE-A@ +CALL-TERM
      plan TREE each NODE-B@ dup 0<> if where s" ," +SQL then
   repeat drop where s" )) IS NOT TRUE" +SQL ;

\ Appends ` AND d(column) = d(c)` for the slot's digest d, nothing for none:
\ constant c `$j::type` where the slot's shape keeps it, else f(c).
: +COLUMN-DIGEST ( ^plan n ^slot str ^rel str -- )
   {: plan node:n sl:^ alias:str where:^ f:str :}
   sl SLOT-DIGEST @ {: d:str :}
   d STR:LEN 0= if exit then
   where s"  AND " +SQL where d +OPEN-CALL
   plan where sl alias NULL-PTR +UNGUARDED-SQL where s" ) = " +SQL where d +OPEN-CALL
   plan where sl SLOT-KIND drop plan node NODE-KNOWN +TYPED? 0= if
      plan where f node +CALL-TERM
   then where s" )" +SQL ;

\ The column slot's `present` column under the alias, NULL-PTR for none.
: PRESENT-SQL ( ^plan ^slot str -- ^rel )
   {: plan sl:^ alias:str :}
   sl SLOT-PRESENT @ {: pc:str :}
   pc STR:LEN 0= if NULL-PTR exit then
   plan NEW-SQL {: v:^ :} plan v alias pc +COL v ;

\ Appends to where that the column slot under the alias holds a value: its
\ `present` column, else the column IS NOT NULL, after its guard.
: +HAS-VALUE ( ^plan ^slot str ^rel -- )
   {: plan sl:^ alias:str where:^ :}
   sl SLOT-GUARD @ STR:LEN 0<> {: guarded:bool :}
   guarded if where s" (" +SQL plan where sl alias +GUARD-AND then
   plan sl alias PRESENT-SQL {: p:^ :}
   p NULL-PTR <> if where p +REL
   else plan where sl alias NULL-PTR +UNGUARDED-SQL where s"  IS NOT NULL" +SQL
   then guarded if where s" )" +SQL then ;

\ Adds to where a guarded entry's guard under the alias, as a condition of
\ its own: several reads of the entry's row then test it once.
: +GUARD ( ^plan ^slot str ^clause -- )
   {: plan sl:^ alias:str where:^ :}
   sl SLOT-GUARD @ {: g:str :}
   g STR:LEN 0= if exit then
   plan NEW-SQL {: v:^ :} plan v alias g +COL plan where v +CONDITION ;

\ Marks the column slot's column sql under the alias to test in where.
: +SLOT-NEED ( ^plan ^clause ^slot str ^rel -- )
   {: plan where:^ sl:^ alias:str sql:^ :}
   plan where sql plan sql REL-HASH plan sl alias PRESENT-SQL +NEED ;

\ Appends to where that column slot holds the constant, by its key if any,
\ its guard aside, or for !(...) none of its IRIs; answers the column it
\ matches.
: +CONSTANT ( ^plan n ^slot str ^rel -- ^rel )
   {: plan node:n sl:^ alias:str where:^ :}
   plan TREE node NEGATED? 0= if
      sl SLOT-KEY @ MATCH nullable
         none OF ENDOF
         some OF {: k:^ :}
            plan node k alias where +KEY-MATCH exit
         ENDOF
      ;MATCH
   then
   sl SLOT-KIND {: shape:n t:str :}
   plan shape SHAPE@ SHAPE-IN @ {: f:str :}
   plan sl alias NULL-PTR SLOT-SQL {: col:^ :}
   plan TREE node NEGATED? 0= if
      where col +REL where s"  = " +SQL
      plan where shape plan node NODE-KNOWN +TYPED? 0= if
         plan where f node +CALL-TERM
      then
      plan node sl alias where f +COLUMN-DIGEST col exit
   then
   plan sl alias where +HAS-VALUE
   plan TREE node NODE-A@ 0= if col exit then
   where s"  AND " +SQL plan node sl alias NULL-PTR where +NOT-IN col ;

\ The constant a column slot holds, to where; a negated one tests the
\ column at the end of where.
: +HELD-CONSTANT ( ^plan n ^slot str ^joins nullable<clause> -- )
   {: plan node:n sl:^ alias:str j:^ w:nullable<clause> :}
   w MATCH nullable
      none OF exit ENDOF
      some OF ENDOF
   ;MATCH {: where:^ :}
   plan NEW-SQL {: v:^ :}
   plan TREE node NEGATED? if
      plan where sl alias plan sl alias j SLOT-SQL +SLOT-NEED
      plan node sl alias j v +NOT-IN plan where v +CONDITION exit
   then
   plan sl alias where +GUARD
   plan node sl alias v +CONSTANT {: col:^ :} plan where v col +HELD ;

\ Appends the pair match of the IRI pred's keys under key k and the members
\ of the list slot sl takes, `call(k, col) = ANY(call(keys, v1) || ...)`,
\ its guard aside; `false` for none.
: +PAIR-MATCH ( ^plan n n ^key ^slot ^pair str ^rel -- )
   {: plan pred:n list:n k:^ sl:^ r:^ alias:str v:^ :}
   sl SLOT-KIND drop {: shape:n :}
   plan shape SHAPE@ SHAPE-IN @ {: in:str :}
   r PAIR-CALL @ {: f:str :}
   plan NEW-SQL {: ins:^ :}
   list begin dup 0<> while
      {: each:n :}
      plan TREE each NODE-A@ {: c:n :}
      plan c sl TERM-FITS? if
         ins s"  || " +SEP ins f +OPEN-CALL
         plan pred k ins +KEY-ARRAY ins s" , " +SQL
         plan ins shape plan c NODE-KNOWN +TYPED? 0= if
            plan ins in c +CALL-TERM
         then ins s" )" +SQL
      then plan TREE each NODE-B@
   repeat drop
   ins EMPTY? if v s" false" +SQL exit then
   v f +OPEN-CALL plan v k alias +KEY-COL
   v s" , " +SQL plan v sl alias NULL-PTR +UNGUARDED-SQL
   v s" ) = ANY(" +SQL v ins +REL v s" )" +SQL ;

\ Adds to where the pair match of IRI pred, keyed by k, and the list at
\ slot sl, which drops a NULL of both columns.
: +PAIR-AT ( ^plan n n ^key ^slot str ^clause -- )
   {: plan pred:n list:n k:^ sl:^ alias:str where:^ :}
   plan NEW-SQL {: v:^ :} plan NEW-SQL {: x:^ :}
   plan x k alias +KEY-COL
   sl SLOT-PAIR @ MATCH nullable
      none OF ENDOF
      some OF {: r:^ :} plan pred list k sl r alias v +PAIR-MATCH ENDOF
   ;MATCH
   plan where v x NULLABLE:SOME plan sl alias NULL-PTR SLOT-SQL NULLABLE:SOME
   +STRICT ;

\ Whether the slot, read through j, is a column under an alias: a term, or a
\ `lookup` read by a subquery where j is NULL-PTR, is none.
: COLUMN-SLOT? ( ^slot ^joins -- bool )
   {: sl:^ j:^ :}
   sl SLOT-TERM? if false exit then
   sl SLOT-KEY @ LOOKUP-OF NULLABLE:SOME? 0= j NULL-PTR <> or ;

\ A variable's occurrence of the slot under alias to occs, by its key when
\ it has one, a `lookup` read through j; a constant a column holds, to where.
\ With no clause nothing can test a guard, so the value does; where one
\ does, the value is the bare column and the occurrence has no slot.
: +SLOT ( ^plan n ^slot str ^joins ^VEC:vector<binding> nullable<clause> -- )
   {: plan node:n sl:^ alias:str j:^ occs:^ where:nullable<clause> :}
   sl SLOT-KIND {: shape:n t:str :}
   plan TREE node VARIABLE? if
      plan NEW-SQL {: sql:^ :}
      where MATCH nullable
         none OF plan sql sl alias j +SLOT-SQL sl NULLABLE:SOME ENDOF
         some OF {: w:^ :}
            plan sql sl alias j +UNGUARDED-SQL plan sl alias w +GUARD
            sl SLOT-GUARD @ STR:LEN 0=
            if sl NULLABLE:SOME else NULLABLE:NONE then
         ENDOF
      ;MATCH {: held :}
      shape -1 >  sl SLOT-NOTNULL? 0=  and {: null:bool :}
      sl j COLUMN-SLOT? {: column:bool :}
      plan occs plan node VAR shape sql t NULLABLE:NONE held column alias
      sl SLOT-DIGEST @ sl SLOT-FRAGMENTS @ where OCCUR
      column occs LAST BINDING-COLUMN!
      column sl BARE-INDEXED? and occs LAST BINDING-INDEXED!
      null and if
         where MATCH nullable
            none OF ENDOF
            some OF {: w:^ :} plan w sl alias sql +SLOT-NEED ENDOF
         ;MATCH
      then exit
   then
   shape -1 > if plan node sl alias j where +HELD-CONSTANT then ;

\ Whether two slots of one FROM item are one: a column of one name, shape,
\ `guard` and `lookup` key, or a term of one description source.
: SAME-SLOT? ( ^slot ^slot -- bool )
   {: a:^ b:^ :}
   a b = if true exit then
   a SLOT-COL @ b SLOT-COL @ STR:=
   a SLOT-KIND drop b SLOT-KIND drop = and
   a SLOT-GUARD @ b SLOT-GUARD @ STR:= and 0= if false exit then
   a SLOT-KEY @ LOOKUP-OF NULLABLE:SOME? 0=
   b SLOT-KEY @ LOOKUP-OF NULLABLE:SOME? 0= and if true exit then
   a SLOT-KEY @ b SLOT-KEY @ KEY= ;

\ Whether a record of the list has record r's slot k.
: SLOT-LISTED? ( ^plan ^VEC:vector<n> n n -- bool )
   {: plan list:^ r:n k:n :}
   plan r k RECORD-SLOT {: sl:^ :}
   list VEC:COUNT 0 ?do
      plan list i VEC:AT @ k RECORD-SLOT sl SAME-SLOT? if
         true unloop exit
      then
   loop false ;

\ Of the records, at least one, the first of each different slot k: one
\ record is its own, else a list in the work arena.
: DISTINCT-AT ( ^plan ^VEC:vector<n> n -- ^VEC:vector<n> )
   {: plan recs:^ k:n :}
   recs VEC:COUNT 1 = if recs exit then
   plan WORK-AL 0 [type] n VEC:NEW {: out:^ :}
   recs VEC:COUNT 0 ?do
      recs i VEC:AT @ {: r:n :}
      plan out r k SLOT-LISTED? 0= if r out VEC:PUSH ! then
   loop out ;

\ A triple that reads a FROM item under one alias, its records, and their
\ DISTINCT-AT at the subject, predicate and object, NULL-PTR until asked.
STRUCTURE reader DERIVE addr
   FIELD triple n
   FIELD recs ^VEC:vector<n>
   FIELD s ^VEC:vector<n>
   FIELD p ^VEC:vector<n>
   FIELD o ^VEC:vector<n>
   \ The triple's part nodes, and part k's class in bits 2k and 2k+1.
   FIELD subject u32
   FIELD predicate u32
   FIELD object u32
   FIELD classes n
   FIELD row nullable<subject-row>  \ the kept row whose pairs it reads
;STRUCTURE

\ The node of the reader's part k.
: READER-PART ( ^reader n -- n )
   {: rd:^ k:n :}
   k 0= if rd READER-SUBJECT @ exit then
   k 1 = if rd READER-PREDICATE @ exit then
   rd READER-OBJECT @ ;

: READER-CLASS ( ^reader n -- n )
   {: rd:^ k:n :} rd READER-CLASSES @ k 2 * rshift 3 and ;

\ The triple over the records as a reader of the parts and classes, in the
\ work arena.
: PARTS-READER ( ^plan n ^VEC:vector<n> n n n n -- ^reader )
   {: plan triple:n recs:^ s:n p:n o:n classes:n :}
   plan WORK-AL [type] reader ALLOC:NEW {: rd:^ :}
   triple rd READER-TRIPLE ! recs rd READER-RECS !
   NULL-PTR rd READER-S ! NULL-PTR rd READER-P ! NULL-PTR rd READER-O !
   s >U32 rd READER-SUBJECT ! p >U32 rd READER-PREDICATE !
   o >U32 rd READER-OBJECT ! classes rd READER-CLASSES !
   NULLABLE:NONE rd READER-ROW ! rd ;

\ The triple over the records as a reader, in the work arena.
: NEW-READER ( ^plan n ^VEC:vector<n> -- ^reader )
   {: plan triple:n recs:^ :}
   plan TREE {: state :}
   state triple 0 PART state triple 1 PART state triple 2 PART
   {: s:n p:n o:n :}
   state s NODE-CLASS state p NODE-CLASS 2 lshift or
   state o NODE-CLASS 4 lshift or {: classes:n :}
   plan triple recs s p o classes PARTS-READER ;

\ Triple item it over the records as a reader, in the work arena.
: READER-OF ( ^plan ^item ^VEC:vector<n> -- ^reader )
   {: plan it:^ recs:^ :}
   it 0 PART-CLASS it 1 PART-CLASS 2 lshift or
   it 2 PART-CLASS 4 lshift or {: classes:n :}
   plan it ITEM-NODE @ recs
   it 0 ITEM-PART it 1 ITEM-PART it 2 ITEM-PART classes PARTS-READER ;

\ The reader's records' DISTINCT-AT part k, found at the first ask.
: SLOTS-AT ( ^plan ^reader n -- ^VEC:vector<n> )
   {: plan rd:^ k:n :}
   k 0 = if rd READER-S else k 1 = if rd READER-P else rd READER-O then then
   dup @ NULL-PTR = if plan rd READER-RECS @ k DISTINCT-AT over ! then @ ;

\ The form of the records' columns at slot k: their one shape, the root
\ of shapes of one root that differ, else generic.
: COLUMNS-FORM ( ^plan ^VEC:vector<n> n -- n )
   {: plan recs:^ k:n :}
   plan recs 0 k RECORD-SHAPE
   recs VEC:COUNT 1 ?do
      {: form:n :} plan recs i k RECORD-SHAPE {: y:n :}
      plan form y ONE-ROOT? 0= if GENERIC unloop exit then
      plan form y UNITED
   loop ;

\ The records' columns at slot k under the alias as one value of their
\ form, a leaf: COALESCE of the columns, or of their terms for generic.
: COALESCE-COLUMNS ( ^plan ^VEC:vector<n> n str -- n ^rel )
   {: plan recs:^ k:n alias:str :}
   plan recs k COLUMNS-FORM {: form:n :}
   plan NEW-SQL {: v:^ :}
   v s" COALESCE(" +SQL
   recs VEC:COUNT 0 ?do
      i 0<> if v s" ," +SQL then
      plan recs i VEC:AT @ k RECORD-SLOT {: sl:^ :}
      form 0< if
         v plan plan recs i k RECORD-SHAPE SHAPE@ SHAPE-OUT @ +OPEN-CALL
         plan v sl alias NULL-PTR +SLOT-SQL v s" )" +SQL
      else plan v sl alias NULL-PTR +SLOT-SQL then
   loop v s" )" +SQL form v ;

\ Appends to where what one column slot needs for the node: not null for
\ a variable, the constant held otherwise.
: +COLUMN-COND ( ^plan n ^slot str ^rel -- )
   {: plan node:n sl:^ alias:str where:^ :}
   plan TREE node VARIABLE? if plan sl alias where +HAS-VALUE exit then
   where s" (" +SQL plan where sl alias +GUARD-AND
   plan node sl alias where +CONSTANT drop
   where s" )" +SQL ;

\ Whether the origin of recs declares its `cols` at slot k `notnull` and
\ recs keep all its columns: the declaration says nothing of a subset.
: COLS-NOTNULL? ( ^plan ^VEC:vector<n> n -- bool )
   {: plan recs:^ k:n :}
   plan recs 0 VEC:AT @ SOURCE@ SOURCE-ORIGIN @ {: o:^ :}
   o ORIGIN-NOTNULL @ k BIT? 0= if false exit then
   o ORIGIN-END @ o ORIGIN-FIRST @ ?do
      plan recs i k SLOT-LISTED? 0= if false unloop exit then
   loop true ;

\ Adds to where `(c1 OR ...)`, each the need of one of the records'
\ columns at slot k; nothing for a variable COLS-NOTNULL? holds of.
: +ANY-COLUMN ( ^plan n ^VEC:vector<n> n str nullable<clause> -- )
   {: plan node:n recs:^ k:n alias:str w:nullable<clause> :}
   w MATCH nullable
      none OF exit ENDOF
      some OF ENDOF
   ;MATCH {: where:^ :}
   plan TREE node VARIABLE? {: var:bool :}
   var plan recs k COLS-NOTNULL? and if exit then
   plan NEW-SQL {: v:^ :}
   v s" (" +SQL
   recs VEC:COUNT 0 ?do
      i 0<> if v s"  OR " +SQL then
      plan recs i VEC:AT @ k RECORD-SLOT {: sl:^ :}
      plan node sl alias v +COLUMN-COND
   loop v s" )" +SQL
   var if plan where v +OWN-TEST else plan where v +CONDITION then ;

\ The part of a spread that reads the store's slot.
: SLOT-PART ( ^slot ^spread-part -- )
   {: sl:^ p:^ :}
   sl SLOT-KIND drop p SPREAD-PART-SHAPE !
   sl SLOT-GUARD @ STR:LEN 0= if sl SLOT-COL @ 0 PART-SOURCE-NAMED
   else sl PART-SOURCE-GUARDED then p SPREAD-PART-SOURCE ! ;

\ The spread of the records' columns at slot k under the alias, in record
\ order, in AL, which may be the work arena's.
: NEW-SPREAD ( ^plan ^VEC:vector<n> n str -- ^spread )
   {: plan recs:^ k:n alias:str :}
   plan AL recs VEC:COUNT [type] spread-part VEC:NEW-N {: ps:^ :}
   recs VEC:COUNT 0 ?do
      plan recs i VEC:AT @ SOURCE@ k SOURCE-SLOT ps i VEC:AT SLOT-PART
   loop
   plan AL [type] spread ALLOC:NEW {: sp:^ :}
   alias sp SPREAD-ALIAS ! ps sp SPREAD-PARTS !
   NULLABLE:NONE sp SPREAD-CHOSEN ! sp ;

\ Whether an index serves `=` on each record's slot k bare.
: SLOTS-INDEXED? ( ^plan ^VEC:vector<n> n -- bool )
   {: plan recs:^ k:n :}
   recs VEC:COUNT 0 ?do
      plan recs i VEC:AT @ SOURCE@ k SOURCE-SLOT BARE-INDEXED? 0=
      if false unloop exit then
   loop true ;

\ Slot k over several columns: a variable binds their COALESCE, or one holds
\ the constant.
: +COLUMNS ( ^plan n ^VEC:vector<n> n str ^VEC:vector<binding>
      nullable<clause> -- )
   {: plan node:n recs:^ k:n alias:str occs:^ where:nullable<clause> :}
   plan TREE node VARIABLE? if
      plan recs k alias COALESCE-COLUMNS {: form:n sql:^ :}
      form 0< if plan recs k alias NEW-SPREAD NULLABLE:SOME
      else NULLABLE:NONE then {: sp :}
      plan occs plan node VAR form sql s" " sp NULLABLE:NONE false s" " s" "
      s" " where OCCUR drop sp NULLABLE:SOME? occs LAST BINDING-COLUMN!
      sp NULLABLE:SOME? plan recs k SLOTS-INDEXED? and occs LAST BINDING-INDEXED!
   then
   plan node recs k alias where +ANY-COLUMN ;

\ How many of the reader's parts from part first on OCCUR binds into
\ occs: its variable ones.
: OCCURRENCES ( ^reader n -- n )
   {: rd:^ first:n :}
   0 3 first do rd i READER-CLASS PART-VAR = if 1+ then loop ;

: CONSTANT? ( ^syntax n -- bool )
   NODE-K dup N-IRI = swap N-LITERAL = or ;

\ Whether the node is a constant that `=` finds equal to no other term.
: UNTYPED? ( ^plan n -- bool )
   {: plan node:n :}
   plan TREE {: state :}
   state node CONSTANT? 0= if false exit then
   state node NODE-K N-IRI = if true exit then
   state node NODE-B@ 0<> if true exit then
   state node PLAIN? ;

\ Whether the list of expressions is not empty and each is UNTYPED?.
: ALL-UNTYPED? ( ^plan n -- bool )
   {: plan list:n :}
   list 0= if false exit then
   list begin dup 0<> while
      {: each:n :}
      plan plan TREE each NODE-A@ UNTYPED? 0= if false exit then
      plan TREE each NODE-B@
   repeat drop true ;

\ Whether node a is the variable v, or an IF whose test asks about v and
\ chooses, where v has shape k, an argument that SETTLES-TO? v.
: SETTLES-TO? ( ^plan n n n -- bool )
   {: plan a:n v:n k:n :} plan TREE {: state :}
   state a v ONE-NAME? if true exit then
   state a NODE-K N-CALL <> if false exit then
   state a OP-IF OP? 0= if false exit then
   state a 0 ARGUMENT@ {: t:n :}
   plan t TEST-CALL {: call:n :}
   call 0= if false exit then
   state state call 0 ARGUMENT@ v ONE-NAME? 0= if false exit then
   plan t k SHAPE-TEST$ ANSWER-CHOICE {: c:n :}
   c 0= if false exit then
   plan state a c ARGUMENT@ v k RECURSE ;

\ The plan's one-member list of constant c, made at the first ask.
: EQ-LIST ( ^plan n -- n )
   {: plan c:n :}
   plan TREE {: state :}
   plan PLAN-EQ-LISTS @ {: ls:^ :}
   ls VEC:COUNT 0 ?do
      ls i VEC:AT @ {: l:n :}
      state l NODE-A@ c = if l unloop exit then
   loop
   state c 0 CONS {: l:n :} l ls VEC:PUSH ! l ;

\ The operands of `=` or sameTerm e, else 0 0.
: EQUAL-OPERANDS ( ^syntax n -- n n )
   {: state e:n :}
   state e OP-EQ OP? if state e NODE-A@ state e NODE-B@ exit then
   state e OP-SAMETERM OP? 0= if 0 0 exit then
   state e 0 ARGUMENT@ state e 1 ARGUMENT@ ;

\ The list a conjunct of e through `&&` holds SETTLES-TO? v of shape k in, and
\ it, 0 0 for none: ALL-UNTYPED? IN's, the UNTYPED? EQ-LIST of `=` or sameTerm.
: CONJUNCT-IN ( ^plan n n n -- n n )
   {: plan e:n v:n k:n :}
   plan TREE {: state :}
   state e OP-AND OP? if
      plan state e NODE-A@ v k RECURSE
      over 0<> if exit then 2drop
      plan state e NODE-B@ v k RECURSE exit
   then
   state e OP-IN OP? if
      plan state e NODE-A@ v k SETTLES-TO? 0= if 0 0 exit then
      state e NODE-B@ {: list:n :}
      plan list ALL-UNTYPED? if list e else 0 0 then exit
   then
   state e EQUAL-OPERANDS {: a:n b:n :}
   a 0= if 0 0 exit then
   plan a v k SETTLES-TO? if plan b UNTYPED? if plan b EQ-LIST e exit then then
   plan b v k SETTLES-TO? if plan a UNTYPED? if plan a EQ-LIST e exit then then
   0 0 ;

\ The list and conjunct of CONJUNCT-IN in a FILTER of the folding group, 0 0
\ for none.
: GROUP-IN ( ^plan n n -- n n )
   {: plan v:n k:n :}
   plan TREE {: state :}
   plan PLAN-COLLECTED @ MATCH nullable none OF 0 0 exit ENDOF some OF ENDOF
   ;MATCH {: fs:^ :}
   fs VEC:COUNT 0 ?do
      fs i VEC:AT @ {: f:n :}
      state f NODE-K N-FILTER = if
         plan state f NODE-A@ v k CONJUNCT-IN
         over 0<> if unloop exit then 2drop
      then
   loop 0 0 ;

\ The key of the reader's part k where it is a constant IRI at one slot
\ keyed on the column slot sl has its `pair` on, else none.
: PAIR-KEY ( ^plan ^reader n ^slot -- nullable<key> )
   {: plan rd:^ k:n sl:^ :}
   rd k READER-CLASS PART-IRI <> if NULLABLE:NONE exit then
   plan rd k SLOTS-AT VEC:COUNT 1 <> if NULLABLE:NONE exit then
   plan rd READER-RECS @ 0 VEC:AT @ k RECORD-SLOT {: ks:^ :}
   ks sl PAIRED-ON? 0= if NULLABLE:NONE exit then
   ks SLOT-KEY @ ;

\ The list the reader's object at one slot is held to and its FILTER
\ conjunct: a constant's EQ-LIST and 0, a variable's GROUP-IN, else 0 0.
: VALUE-LIST ( ^plan ^reader -- n n )
   {: plan rd:^ :}
   rd 2 READER-PART {: o:n :}
   rd 2 READER-CLASS PART-VAR <> if plan o EQ-LIST 0 exit then
   plan o plan rd READER-RECS @ 0 VEC:AT @ 2 RECORD-SLOT SLOT-KIND drop
   GROUP-IN ;

\ The slot of the reader's object where it is one slot with a `pair`, the
\ object a constant or a variable with a VALUE-LIST, else none.
: PAIR-VALUE ( ^plan ^reader -- nullable<slot> )
   {: plan rd:^ :}
   plan rd 2 SLOTS-AT VEC:COUNT 1 <> if NULLABLE:NONE exit then
   plan rd READER-RECS @ 0 VEC:AT @ 2 RECORD-SLOT {: sl:^ :}
   sl SLOT-PAIR @ NULLABLE:SOME? 0= if NULLABLE:NONE exit then
   rd 2 READER-CLASS PART-VAR = if
      plan rd VALUE-LIST drop 0= if NULLABLE:NONE exit then
   then sl NULLABLE:SOME ;

\ Whether a variable part of the reader is bound in an outer layer.
: CORRELATED? ( ^plan ^reader -- bool )
   {: plan rd:^ :}
   3 0 do
      rd i READER-CLASS PART-VAR = if
         plan plan PLAN-OUTER @ plan rd i READER-PART VAR BOUND-IN
         NULLABLE:SOME? if true unloop exit then
      then
   loop false ;

\ The key of the reader's predicate where it pairs the reader's object,
\ else none; a read once per outer row, its row's or its own, pairs none.
: SELF-KEY ( ^plan ^reader -- nullable<key> )
   {: plan rd:^ :}
   rd READER-ROW @ MATCH nullable
      none OF plan rd CORRELATED? ENDOF
      some OF SUBJECT-ROW-OUTER @ ENDOF
   ;MATCH if NULLABLE:NONE exit then
   plan rd PAIR-VALUE MATCH nullable
      none OF NULLABLE:NONE ENDOF
      some OF {: sl:^ :} plan rd 1 sl PAIR-KEY ENDOF
   ;MATCH ;

\ The pairs the reader's row records; none for no row.
: ROW-PAIRS ( ^reader -- nullable<VEC:vector<row-pair>> )
   READER-ROW @ MATCH nullable
      none OF NULLABLE:NONE ENDOF
      some OF SUBJECT-ROW-PAIRS @ ENDOF
   ;MATCH ;

\ Fills pr with part k of reader kr, keyed by key, paired with reader v's
\ object's VALUE-LIST and its conjunct.
: PAIR! ( ^plan ^reader n ^key ^reader ^row-pair -- )
   {: plan kr:^ k:n key:^ v:^ pr:^ :}
   kr READER-TRIPLE @ pr ROW-PAIR-KEY-TRIPLE !  k pr ROW-PAIR-KEY-PART !
   kr k READER-PART pr ROW-PAIR-IRI !  key pr ROW-PAIR-KEY !
   v READER-TRIPLE @ pr ROW-PAIR-VALUE-TRIPLE !
   plan v VALUE-LIST pr ROW-PAIR-CONJUNCT ! pr ROW-PAIR-LIST ! ;

\ The pair that holds the reader's object: its row's record, else, where
\ the row records none for it, its own predicate's, in the work arena;
\ none for a read once per outer row.
: PAIR-OF ( ^plan ^reader -- nullable<row-pair> )
   {: plan rd:^ :}
   rd ROW-PAIRS MATCH nullable
      none OF ENDOF
      some OF {: ps:^ :}
         ps VEC:COUNT 0 ?do
            ps i VEC:AT {: pr:^ :}
            pr ROW-PAIR-VALUE-TRIPLE @ rd READER-TRIPLE @ = if
               pr NULLABLE:SOME unloop exit
            then
         loop
      ENDOF
   ;MATCH
   plan rd SELF-KEY MATCH nullable
      none OF NULLABLE:NONE ENDOF
      some OF {: k:^ :}
         plan WORK-AL [type] row-pair ALLOC:NEW {: pr:^ :}
         plan rd 1 k rd pr PAIR! pr NULLABLE:SOME
      ENDOF
   ;MATCH ;

\ Whether the reader's part k is a side of a pair PAIR-OF finds for a reader
\ of its row, whose value side writes it; a variable object still binds.
: PAIRED-PART? ( ^plan ^reader n -- bool )
   {: plan rd:^ k:n :}
   k 2 = rd 2 READER-CLASS PART-VAR = and if false exit then
   rd READER-TRIPLE @ {: t:n :}
   rd ROW-PAIRS MATCH nullable
      none OF ENDOF
      some OF {: ps:^ :}
         ps VEC:COUNT 0 ?do
            ps i VEC:AT {: pr:^ :}
            pr ROW-PAIR-KEY-TRIPLE @ t =  pr ROW-PAIR-KEY-PART @ k =  and
            pr ROW-PAIR-VALUE-TRIPLE @ t =  k 2 =  and  or
            if true unloop exit then
         loop
      ENDOF
   ;MATCH
   k 0= if false exit then
   plan rd SELF-KEY NULLABLE:SOME? ;

\ Adds to where the pair pr of the reader's object, as one condition; the
\ sql of a variable object's occurrence, last of occs, holds pr's conjunct.
: +PAIRED ( ^plan ^row-pair ^reader str ^VEC:vector<binding>
      nullable<clause> -- )
   {: plan pr:^ rd:^ alias:str occs:^ w:nullable<clause> :}
   w MATCH nullable
      none OF exit ENDOF
      some OF ENDOF
   ;MATCH {: where:^ :}
   plan pr ROW-PAIR-IRI @ pr ROW-PAIR-LIST @ pr ROW-PAIR-KEY @
   plan rd READER-RECS @ 0 VEC:AT @ 2 RECORD-SLOT alias where +PAIR-AT
   pr ROW-PAIR-CONJUNCT @ {: e:n :}
   e 0= if exit then
   occs LAST BINDING-SQL @ {: sql:^ :} sql REL-TEXTS @ {: ts:^ :}
   ts TEXTS-HOLDS @ MATCH nullable
      none OF
         ts TEXTS-AL @ 0 [type] pair-hold VEC:NEW
         dup NULLABLE:SOME ts TEXTS-HOLDS !
      ENDOF
      some OF ENDOF
   ;MATCH VEC:PUSH {: h:^ :}
   sql h PAIR-HOLD-REL ! e h PAIR-HOLD-CONJUNCT ! ;

\ The triple's part k for the records under the alias: one slot where
\ they read one column or term there, else their several columns.
: +PART-SQL ( ^plan ^reader n str ^joins ^VEC:vector<binding>
      nullable<clause> -- )
   {: plan rd:^ k:n alias:str j:^ occs:^ where:nullable<clause> :}
   rd k READER-PART {: node:n :}
   plan rd k SLOTS-AT {: cols:^ :}
   cols VEC:COUNT 1 = if
      plan node plan cols 0 VEC:AT @ SOURCE@ k SOURCE-SLOT alias j occs where
      +SLOT exit
   then plan node cols k alias occs where +COLUMNS ;

\ The `carries` key of a column slot that has one.
: CARRIES-KEY ( ^slot -- ^key )
   SLOT-CARRIES @ MATCH nullable
      none OF NULL-PTR ENDOF
      some OF CARRY-KEY @ ENDOF
   ;MATCH ;

\ Adds to where the key match of each type constant moved into the triple;
\ a record without `carries` is no live choice of the group it was moved in.
: +TYPE-MATCHES ( ^plan ^reader str nullable<clause> -- )
   {: plan rd:^ alias:str w:nullable<clause> :}
   w MATCH nullable
      none OF exit ENDOF
      some OF ENDOF
   ;MATCH {: where:^ :}
   plan PLAN-TYPE-MATCHES @ MATCH nullable
      none OF exit ENDOF
      some OF ENDOF
   ;MATCH {: list:^ :}
   rd READER-RECS @ 0 VEC:AT @ {: r:n :}
   list VEC:COUNT 0 ?do
      list i VEC:AT {: e:^ :}
      e TYPE-MATCH-TRIPLE @ rd READER-TRIPLE @ = if
         plan r e TYPE-MATCH-PART @ RECORD-SLOT CARRIES-KEY {: k:^ :}
         k NULL-PTR <> if
            plan NEW-SQL {: v:^ :}
            plan e TYPE-MATCH-NODE @ k alias v +KEY-MATCH {: col:^ :}
            plan where v col +HELD
         then
      then
   loop ;

\ The slots from part first on of the records, of one description source,
\ under the alias through j. A paired part writes its guard, its pair the match.
: SLOTS-SQL ( ^plan ^reader str ^joins ^VEC:vector<binding> nullable<clause>
      n -- )
   {: plan rd:^ alias:str j:^ occs:^ where:nullable<clause> first:n :}
   3 first do
      plan rd i PAIRED-PART? if
         plan rd READER-RECS @ 0 VEC:AT @ i RECORD-SLOT {: sl:^ :}
         where MATCH nullable
            none OF ENDOF
            some OF {: w:^ :} plan sl alias w +GUARD ENDOF
         ;MATCH
      else plan rd i alias j occs where +PART-SQL then
   loop
   plan rd PAIR-OF MATCH nullable
      none OF ENDOF
      some OF {: pr:^ :} plan pr rd alias occs where +PAIRED ENDOF
   ;MATCH plan rd alias where +TYPE-MATCHES ;

\ r's FROM, joined for one more item; the item is r's table where it is the
\ first.
: JOIN-FROM ( ^relation str -- ^rel )
   {: r:^ item:str :}
   r RELATION-FROM @ {: from:^ :}
   from EMPTY? if item r RELATION-TABLE ! then
   r s"  CROSS JOIN " +JOIN 1 r +TABLES from ;

: +FROM ( ^relation str str -- )
   {: r:^ item:str alias:str :}
   r item JOIN-FROM {: from:^ :}
   from item +TEXT from s"  AS " +TEXT from alias +TEXT ;

\ Appends origin o's `rows` F; where scan holds at the statement's own
\ level, in a scan slot it opens and marks v as holding. Below, a slot's
\ text reaches readers through joins and conditions no level check sees.
: +ROWS-SOURCE ( ^plan ^rel ^origin bool -- )
   {: plan v:^ o:^ scan:bool :}
   scan 0= if plan v o +ROWS-F exit then
   plan PLAN-LEVELS @ VEC:COUNT 1 <> if plan v o +ROWS-F exit then
   plan PLAN-STATEMENT @ {: ts:^ :} ts NEW-REL {: slot:^ :}
   plan slot o +ROWS-F  v slot NULLABLE:SOME END-OPEN  v +OPENS
   ts TEXTS-AL @ [type] scan-slot ALLOC:NEW {: s:^ :}
   slot s SCAN-SLOT-REL !  o s SCAN-SLOT-ORIGIN !
   plan PLAN-SCANS @ s SCAN-SLOT-NEXT !  s NULLABLE:SOME plan PLAN-SCANS ! ;

\ Refills each open scan slot with its origin's `scan` S where r's FROM holds
\ one and not stop: r's reader may end before its last row. None is open
\ after.
: FILL-SCANS ( ^plan ^relation bool -- )
   {: plan r:^ stop:bool :}
   plan PLAN-SCANS @  NULLABLE:NONE plan PLAN-SCANS !
   stop r RELATION-FROM @ OPENS? 0= or if drop exit then
   begin
      MATCH nullable
         none OF exit ENDOF
         some OF {: s:^ :}
            s SCAN-SLOT-REL @ s SCAN-SLOT-ORIGIN @ ORIGIN-SCAN @ REFILL
            s SCAN-SLOT-NEXT @
         ENDOF
      ;MATCH
   again ;

\ A rows read under `u`, in the allocator of r's FROM's texts: it lasts as
\ that FROM does.
: U-READ ( ^relation -- ^rows-read )
   {: r:^ :}
   r RELATION-FROM @ REL-TEXTS @ TEXTS-AL @ [type] rows-read ALLOC:NEW
   {: rd:^ :}
   NULLABLE:NONE rd ROWS-READ-NEXT !  -1 rd ROWS-READ-NUMBER !
   NULLABLE:NONE rd ROWS-READ-FIRST !  NULLABLE:NONE rd ROWS-READ-LAST !
   NULL-PTR rd ROWS-READ-LIST ! rd ;

\ Notes in r its read of origin o under the alias, tested as t says, where
\ o has a `scan` and the read begins r's FROM.
: NOTE-READ ( ^plan ^relation ^origin row-test str -- )
   {: plan r:^ o:^ t:row-test alias:str :}
   o ORIGIN-SCAN @ STR:LEN 0= if exit then
   r RELATION-FROM @ EMPTY? 0= if exit then
   plan alias ROWS-READ-OF MATCH nullable
      none OF r U-READ ENDOF
      some OF ENDOF
   ;MATCH {: x:^ :}
   o x ROWS-READ-ORIGIN !  t x ROWS-READ-TEST !  x r RELATION-READ ! ;

\ col, not empty, under the alias.
: ALIAS-COLUMN ( ^plan str str -- ^rel )
   {: plan alias:str col:str :}
   plan NEW-SQL {: v:^ :}
   v alias +SQL v s" ." +SQL v col +SQL v ;

\ The FROM item of o's rows as t tests them, with c and d, c alone or
\ neither, and whether it tests c and whether d.
: ROW-TESTS ( ^origin row-test -- str bool bool )
   {: o:^ t:row-test :}
   t MATCH row-test
      scoped OF o ORIGIN-FROM @ true true ENDOF
      unscoped OF o ORIGIN-UNSCOPED @ true false ENDOF
      untested OF o ORIGIN-ROWS @ false false ENDOF
   ;MATCH ;

\ Adds to where the `rows` column col of the read under the alias, past its
\ fence: the place of col in the alias's rows read where it has one.
: +FENCED-TEST ( ^plan ^clause str str -- )
   {: plan where:^ alias:str col:str :}
   plan NEW-SQL {: v:^ :} plan v alias col +COL plan where v +OWN-TEST ;

\ Appends o's `rows` F under the alias to r, read in a LATERAL OFFSET 0 fence
\ by the key under u and t's c beside it, so an index of F's rows where c is
\ true can serve the read, and t's d in r's WHERE; own as +ROWS-READ. A read
\ of no list that is r's own is noted tested by c alone: r's WHERE holds d.
: +KEYED-READ ( ^plan ^relation ^origin row-test str bool ^rel -- )
   {: plan r:^ o:^ t:row-test alias:str own:bool key:^ :}
   o t ROW-TESTS {: item:str c-test:bool d-test:bool :}
   plan alias ROWS-READ-OF {: rd :}
   own rd NULLABLE:SOME? 0= and c-test and
   if ROW-TEST-UNSCOPED else t then {: noted:row-test :}
   plan r o noted alias NOTE-READ
   r item JOIN-FROM {: from:^ :}
   from s" LATERAL (SELECT " +SQL
   rd MATCH nullable
      none OF from s" * " +SQL ENDOF
      some OF ROWS-READ-LIST @ NULLABLE:SOME from swap END-OPEN ENDOF
   ;MATCH
   from s" FROM " +SQL plan from o +ROWS-F from s"  AS u WHERE " +SQL
   c-test if
      from s" u." +SQL from o ORIGIN-WHERE @ +TEXT from s"  AND " +SQL
   then
   from key +REL from s"  OFFSET 0) AS " +SQL from alias +TEXT
   r RELATION-WHERE @ {: where:^ :}
   o ORIGIN-SCOPE @ {: d:str :}
   d-test d STR:LEN 0<> and if plan where alias d +FENCED-TEST then ;

\ Appends o's read under the alias to r, tested as t says, by +ROWS-SOURCE
\ inside any head, call or rows read's list; item stays r's table. own: r's
\ FROM is this read alone, so a `rows` F read whole is written bare, its
\ tests in r's WHERE, and NOTE-READ notes it untested. scan: a read through a
\ scan slot, which nothing notes. key: the comparison under u that gives the
\ read its key, which +KEYED-READ writes, else NULL-PTR.
: +ROWS-READ ( ^plan ^relation ^origin row-test str bool bool ^rel -- )
   {: plan r:^ o:^ t:row-test alias:str own:bool scan:bool key:^ :}
   key NULL-PTR <> if plan r o t alias own key +KEYED-READ exit then
   o t ROW-TESTS {: item:str c-test:bool d-test:bool :}
   plan alias ROWS-READ-OF {: rd :}
   o ORIGIN-HEAD @ {: h:n :}
   o ORIGIN-SCOPE @ {: d:str :}
   own rd NULLABLE:SOME? 0= and c-test and o ORIGIN-ROWS @ STR:LEN 0<> and if
      plan r o ROW-TEST-UNTESTED alias NOTE-READ
      r item JOIN-FROM {: from:^ :}
      plan from o +ROWS-F from s"  AS " +SQL from alias +TEXT
      r RELATION-WHERE @ {: where:^ :}
      plan where plan alias o ORIGIN-WHERE @ ALIAS-COLUMN +OWN-TEST
      d-test d STR:LEN 0<> and if
         plan where plan alias d ALIAS-COLUMN +OWN-TEST
      then exit
   then
   scan 0= if plan r o t alias NOTE-READ then
   rd NULLABLE:SOME? 0= o ORIGIN-CALL @ 0< and scan 0= and if
      h 0< if r item alias +FROM exit then
      o ORIGIN-ROWS @ STR:LEN 0= if
         r item JOIN-FROM {: from:^ :}
         plan from h +HEAD from s"  AS " +SQL from alias +TEXT exit
      then
   then
   r item JOIN-FROM {: from:^ :}
   rd NULLABLE:SOME? 0= c-test 0= and if
      plan from o scan +ROWS-SOURCE from s"  AS " +SQL from alias +TEXT exit
   then
   from s" (SELECT " +SQL
   rd MATCH nullable
      none OF from s" * " +SQL ENDOF
      some OF ROWS-READ-LIST @ NULLABLE:SOME from swap END-OPEN ENDOF
   ;MATCH
   from s" FROM " +SQL plan from o scan +ROWS-SOURCE from s"  AS u" +SQL
   c-test if from s"  WHERE u." +SQL from o ORIGIN-WHERE @ +TEXT then
   d-test d STR:LEN 0<> and if from s"  AND u." +SQL from d +TEXT then
   from s" ) AS " +SQL from alias +TEXT ;

\ Appends the source's read of F under the alias to r, tested as t says; own
\ and key as +ROWS-READ.
: +READ-KEYED ( ^plan ^relation ^source row-test str bool ^rel -- )
   {: plan r:^ src:^ t:row-test alias:str own:bool key:^ :}
   plan r src SOURCE-ORIGIN @ t alias own false key +ROWS-READ ;

\ +READ-KEYED with no key.
: +READ-FROM ( ^plan ^relation ^source row-test str bool -- )
   NULL-PTR +READ-KEYED ;

\ The FROM of a read of origin o, tested as t says, under the alias of
\ number k, `u` for -1, as a read through +ROWS-SOURCE's scan slot writes it.
: SCAN-FROM ( ^plan ^origin row-test n -- ^rel )
   {: plan o:^ t:row-test k:n :}
   k 0< if s" u" else plan k ALIAS-AT then {: alias:str :}
   plan WORK-AL [type] relation ALLOC:NEW {: r:^ :}
   plan NEW-SQL NULL-PTR NULL-PTR r INIT-RELATION
   plan r o t alias false true NULL-PTR +ROWS-READ r RELATION-FROM @ ;

\ Whether the reader's records read part k from one slot.
: ONE-SLOT? ( ^plan ^reader n -- bool ) SLOTS-AT VEC:COUNT 1 = ;

\ Whether the reader's records read one subject slot, a unique column.
: UNIQUE-SUBJECT? ( ^plan ^reader -- bool )
   {: plan rd:^ :}
   plan rd 0 ONE-SLOT? 0= if false exit then
   plan rd READER-RECS @ 0 VEC:AT @ 0 RECORD-SLOT SLOT-UNIQUE? ;

: IN? ( ^syntax n -- bool )
   {: state e:n :}
   state e NODE-OP@ OP-IN OP-NOT-IN BETWEEN? ;

: HAS-KEY? ( ^slot -- bool )
   SLOT-KEY @ MATCH nullable
      none OF false ENDOF
      some OF drop true ENDOF
   ;MATCH ;

\ Whether a constant of the triple with a key name is read from one slot
\ with a key, so +CONSTANT matches it through the key or a pair holds it.
: PINS-KEY? ( ^plan ^reader -- bool )
   {: plan rd:^ :}
   3 0 do
      rd i READER-CLASS PART-IRI PART-NAMED BETWEEN?
      plan rd i ONE-SLOT? and
      plan rd READER-RECS @ 0 VEC:AT @ i RECORD-SLOT HAS-KEY? and
      if true unloop exit then
   loop false ;

\ The terms of column k of the VALUES, a list in row order, 0 where one is
\ UNDEF.
: COLUMN-TERMS ( ^syntax n n -- n )
   {: state node:n k:n :}
   0 state node NODE-B@ begin dup 0<> while
      {: tail:n list:n :}
      state state list NODE-A@ k ROW-CELL {: t:n :}
      state t NODE-K N-UNDEF = if 0 exit then
      state t tail CONS state list NODE-B@
   repeat drop state swap REVERSE ;

\ The plan's data-set of column k of the VALUES, made at the first ask.
: COLUMN-SET ( ^plan n n -- ^data-set )
   {: plan node:n k:n :}
   plan PLAN-DATA-SETS @ {: ds:^ :}
   ds VEC:COUNT 0 ?do
      ds i VEC:AT @ {: d:^ :}
      d DATA-SET-VALUES @ node = d DATA-SET-COLUMN @ k = and
      if d unloop exit then
   loop
   plan PLAN-STATEMENT @ TEXTS-AL @ [type] data-set ALLOC:NEW {: d:^ :}
   node d DATA-SET-VALUES ! k d DATA-SET-COLUMN !
   plan TREE node k COLUMN-TERMS d DATA-SET-TERMS !
   NULLABLE:NONE d DATA-SET-CTE ! d ds VEC:PUSH ! d ;

\ The data-set of the VALUES' column of variable v; NULL-PTR where it has no
\ such column, no row or an UNDEF there.
: VARIABLE-SET ( ^plan n n -- ^data-set )
   {: plan node:n v:n :}
   plan TREE {: state :}
   0 state node NODE-A@ begin dup 0<> while
      {: k:n list:n :}
      state state list NODE-A@ v ONE-NAME? if
         plan node k COLUMN-SET {: d:^ :}
         d DATA-SET-TERMS @ 0= if NULL-PTR else d then exit
      then k 1+ state list NODE-B@
   repeat 2drop NULL-PTR ;

\ The terms of variable v's first data-set of a VALUES PLAN-COLLECTED lists,
\ 0 for none.
: JOINED-IN ( ^plan n -- n )
   {: plan v:n :}
   plan PLAN-COLLECTED @ MATCH nullable none OF 0 exit ENDOF some OF ENDOF
   ;MATCH {: es:^ :}
   es VEC:COUNT 0 ?do
      es i VEC:AT @ {: e:n :}
      plan TREE e NODE-K N-VALUES = if
         plan e v VARIABLE-SET {: d:^ :}
         d NULL-PTR <> if d DATA-SET-TERMS @ unloop exit then
      then
   loop 0 ;

\ The part of the triple holding a variable the records read from one slot
\ with a key, its list by GROUP-IN, else JOINED-IN, and the key; -1, 0 and
\ none for none.
: KEYED-IN-SLOT ( ^plan ^reader -- n n nullable<key> )
   {: plan rd:^ :}
   rd READER-RECS @ 0 VEC:AT @ {: r:n :}
   3 0 do
      rd i READER-PART {: v:n :}
      plan r i RECORD-SLOT SLOT-KEY @ {: key :}
      rd i READER-CLASS PART-VAR = plan rd i ONE-SLOT? and
      key NULLABLE:SOME? and if
         plan v plan r i RECORD-SLOT SLOT-KIND drop GROUP-IN drop
         dup 0= if drop plan v JOINED-IN then {: list:n :}
         list 0<> if i list key unloop exit then
      then
   loop -1 0 NULLABLE:NONE ;

\ Whether the reader's records read one subject slot, a column.
: COLUMN-SUBJECT? ( ^plan ^reader -- bool )
   {: plan rd:^ :}
   plan rd 0 ONE-SLOT? 0= if false exit then
   plan rd READER-RECS @ 0 VEC:AT @ 0 RECORD-SLOT SLOT-KIND drop -1 > ;

\ Whether the triple's subject is a constant the records read from one
\ column.
: PINS-SUBJECT? ( ^plan ^reader -- bool )
   {: plan rd:^ :}
   rd 0 READER-CLASS PART-VAR = if false exit then
   plan rd COLUMN-SUBJECT? ;

\ For a source with `rows` and `scope`, adds to where that F where c and d
\ are true holds the triple's constant subject, which gives d to its rows.
\ It reads F by the subject and c in an OFFSET 0 fence and tests d outside
\ it, as store.f's `rows` rule says.
: +SUBJECT-EXISTS ( ^plan ^reader ^source ^clause -- )
   {: plan rd:^ src:^ where:^ :}
   rd 0 READER-PART {: node:n :}
   src SOURCE-S @ {: sl:^ :}
   plan sl SLOT-KIND drop SHAPE@ SHAPE-IN @ {: f:str :}
   src SOURCE-ORIGIN @ {: o:^ :}
   plan NEW-SQL {: v:^ :}
   v +SELECTS v s" EXISTS (SELECT FROM (SELECT * FROM " +SQL plan v o +ROWS-F
   v s"  AS u WHERE u." +SQL v o ORIGIN-WHERE @ +TEXT v s"  AND " +SQL
   plan v sl s" u" NULL-PTR +SLOT-SQL v s"  = " +SQL
   plan v f node +CALL-TERM v s"  OFFSET 0) AS x WHERE x." +SQL
   v o ORIGIN-SCOPE @ +TEXT v s" )" +SQL
   plan where v +CONDITION ;

\ Adds to where the triple's KEYED-IN-SLOT key match under alias, which
\ narrows F's rows and gives d to F's rows where c is true.
: +SLOT-IN ( ^plan ^reader str ^joins nullable<clause> -- )
   {: plan rd:^ alias:str j:^ w:nullable<clause> :}
   w MATCH nullable
      none OF exit ENDOF
      some OF ENDOF
   ;MATCH {: where:^ :}
   plan rd KEYED-IN-SLOT MATCH nullable
      none OF 2drop ENDOF
      some OF {: k:n list:n key:^ :}
         plan rd READER-RECS @ 0 VEC:AT @ k RECORD-SLOT {: sl:^ :}
         plan sl alias where +GUARD
         plan NEW-SQL {: v:^ :}
         plan key sl SLOT-KIND drop alias list v +KEYED-IN
         plan where v plan sl alias j SLOT-SQL NULLABLE:SOME
         NULLABLE:NONE +STRICT
      ENDOF
   ;MATCH ;

\ Whether the slot takes a member of the list.
: TAKES-ANY? ( ^plan ^slot n -- bool )
   {: plan sl:^ list:n :}
   list begin dup 0<> while
      {: each:n :}
      plan plan TREE each NODE-A@ sl TERM-FITS? if true exit then
      plan TREE each NODE-B@
   repeat drop false ;

\ `c,...` of the members c the column slot takes, `$j::type` where its shape
\ keeps c, else in(c), each in `d(...)` for a non-empty digest d.
: TAKEN-SQL ( ^plan ^slot n str -- ^rel )
   {: plan sl:^ list:n d:str :}
   sl SLOT-KIND drop {: shape:n :}
   plan shape SHAPE@ SHAPE-IN @ {: f:str :}
   plan NEW-SQL {: ins:^ :}
   list begin dup 0<> while
      {: each:n :}
      plan TREE each NODE-A@ {: c:n :}
      plan c sl TERM-FITS? if
         ins s" ," +SEP
         d STR:LEN 0<> if ins d +OPEN-CALL then
         plan ins shape plan c NODE-KNOWN +TYPED? 0= if
            plan ins f c +CALL-TERM
         then
         d STR:LEN 0<> if ins s" )" +SQL then
      then plan TREE each NODE-B@
   repeat drop ins ;

\ `(VALUES (t),...)` of the list's terms; PostgreSQL names its one column
\ column1.
: TERMS-TABLE ( ^plan n -- ^rel )
   {: plan first:n :}
   plan NEW-SQL {: v:^ :}
   v s" (VALUES " +SQL
   first begin dup 0<> while
      {: list:n :}
      list first <> if v s" ," +SQL then
      v s" (" +SQL plan v plan TREE list NODE-A@ +TERM-ARG v s" )" +SQL
      plan TREE list NODE-B@
   repeat drop v s" )" +SQL v ;

\ The CTE of the data-set's terms, written at the first ask. LIST-CTE lists
\ it uncounted: its terms hide no `=` from a derived table's reads.
: SET-CTE ( ^plan ^data-set -- ^cte )
   {: plan d:^ :}
   d DATA-SET-CTE @ MATCH nullable none OF ENDOF some OF exit ENDOF ;MATCH
   plan NEXT-ALIAS {: name:str :}
   plan plan PLAN-STATEMENT @ [: plan d DATA-SET-TERMS @ TERMS-TABLE ;]
      IN-TEXTS-REL {: body:^ :}
   plan PLAN-STATEMENT @ TEXTS-AL @ name CTE-AS-MATERIALIZED false body
   NEW-CTE {: c:^ :}
   plan PLAN-CTES @ c LIST-CTE
   c NULLABLE:SOME d DATA-SET-CTE ! c ;

\ Appends that the value before it, the column slot's or its digest f's
\ unless f is empty, is one of the list's: IN it, else of set d's terms: =
\ its one term, or = ANY of its CTE.
: +ONE-OF ( ^plan ^slot n ^data-set str ^rel -- )
   {: plan sl:^ list:n d:^ f:str v:^ :}
   d NULL-PTR = if
      v s"  IN (" +SQL v plan sl list f TAKEN-SQL +REL v s" )" +SQL exit
   then
   plan sl SLOT-KIND drop SHAPE@ SHAPE-IN @ {: in:str :}
   d DATA-SET-TERMS @ {: terms:n :}
   plan TREE terms NODE-B@ 0= if
      v s"  = " +SQL
      f STR:LEN 0<> if v f +OPEN-CALL then
      v in +OPEN-CALL plan v plan TREE terms NODE-A@ +TERM-ARG v s" )" +SQL
      f STR:LEN 0<> if v s" )" +SQL then exit
   then
   plan d SET-CTE {: c:^ :}
   v +SELECTS v s"  = ANY(ARRAY(SELECT " +SQL
   f STR:LEN 0<> if v f +OPEN-CALL then
   v in +OPEN-CALL
   v c CTE-NAME @ +SQL v s" .column1)" +SQL
   f STR:LEN 0<> if v s" )" +SQL then
   v s"  FROM " +SQL v c +CTE-NAME v s" ))" +SQL ;

\ Appends that column slot sl under the alias, its guard aside, holds a
\ member of the list, d's unless NULL-PTR: by its key, else it and its digest.
: +MEMBER-HELD ( ^plan ^slot str n ^data-set ^rel -- )
   {: plan sl:^ alias:str list:n d:^ v:^ :}
   sl SLOT-KEY @ MATCH nullable
      none OF ENDOF
      some OF {: key:^ :}
         plan key sl SLOT-KIND drop alias list v +KEYED-IN exit
      ENDOF
   ;MATCH
   plan v sl alias NULL-PTR +UNGUARDED-SQL plan sl list d s" " v +ONE-OF
   sl SLOT-DIGEST @ {: f:str :}
   f STR:LEN 0= if exit then
   v s"  AND " +SQL v f +OPEN-CALL
   plan v sl alias NULL-PTR +UNGUARDED-SQL v s" )" +SQL
   plan sl list d f v +ONE-OF ;

\ +MEMBER-HELD of the entry after its guard.
: +ENTRY-IN ( ^plan ^slot str n ^data-set ^rel -- )
   {: plan sl:^ alias:str list:n d:^ v:^ :}
   v s" (" +SQL plan v sl alias +GUARD-AND
   plan sl alias list d v +MEMBER-HELD v s" )" +SQL ;

\ The list limiting variable v at a column of the shape: d's terms unless
\ NULL-PTR, else GROUP-IN's.
: LIST-AT ( ^plan n ^data-set n -- n )
   {: plan v:n d:^ shape:n :}
   d NULL-PTR <> if d DATA-SET-TERMS @ exit then
   plan v shape GROUP-IN drop ;

\ The member of lists at the shape's place in shapes, 0 where shapes lacks
\ it.
: SHAPE-LIST ( ^VEC:vector<n> ^VEC:vector<n> n -- n )
   {: shapes:^ lists:^ shape:n :}
   shapes VEC:COUNT 0 ?do
      shapes i VEC:AT @ shape = if lists i VEC:AT @ unloop exit then
   loop 0 ;

\ `(arm OR ...)` of variable v read from the records' columns at slot k
\ under the alias: +ENTRY-IN of each column taking a member of its LIST-AT,
\ `false` for none; NULL-PTR where a column has no list.
: SPREAD-IN-SQL ( ^plan n ^data-set ^VEC:vector<n> n str -- ^rel )
   {: plan v:n d:^ recs:^ k:n alias:str :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan WORK-AL 0 [type] n VEC:NEW {: shapes:^ :}
   plan WORK-AL 0 [type] n VEC:NEW {: lists:^ :}
   recs VEC:COUNT 0 ?do
      plan recs i VEC:AT @ k RECORD-SLOT {: sl:^ :}
      sl SLOT-KIND drop {: shape:n :}
      shapes lists shape SHAPE-LIST 0= if
         plan v d shape LIST-AT
         dup 0= if drop work mark ARENA:CUT NULL-PTR unloop exit then
         lists VEC:PUSH !  shape shapes VEC:PUSH !
      then
   loop
   plan NEW-SQL {: arms:^ :}
   recs VEC:COUNT 0 ?do
      plan recs i VEC:AT @ k RECORD-SLOT {: sl:^ :}
      shapes lists sl SLOT-KIND drop SHAPE-LIST {: list:n :}
      plan sl list TAKES-ANY? if
         arms s"  OR " +SEP plan sl alias list d arms +ENTRY-IN
      then
   loop work mark ARENA:CUT
   plan NEW-SQL {: w:^ :}
   arms EMPTY? if w s" false" +SQL w exit then
   w s" (" +SQL w arms +REL w s" )" +SQL w ;

\ Adds to where SPREAD-IN-SQL of each part from first on holding a variable
\ the reader's records read from several columns.
: +SPREAD-IN ( ^plan ^reader str ^clause n -- )
   {: plan rd:^ alias:str where:^ first:n :}
   3 first ?do
      rd i READER-PART {: v:n :}
      rd i READER-CLASS PART-VAR = if
         plan rd i SLOTS-AT {: cols:^ :}
         cols VEC:COUNT 1 > if
            plan v NULL-PTR cols i alias SPREAD-IN-SQL {: sql:^ :}
            sql NULL-PTR <> if plan where sql +CONDITION then
         then
      then
   loop ;

\ Adds to where that the variable at the reader's part k holds a term of its
\ column of the VALUES, where it has one; narrowing tests a term slot.
: +PART-SET ( ^plan ^reader n n str ^joins ^clause -- )
   {: plan rd:^ node:n k:n alias:str j:^ where:^ :}
   rd k READER-PART {: v:n :}
   plan node v VARIABLE-SET {: d:^ :}
   d NULL-PTR = if exit then
   plan rd k SLOTS-AT {: cols:^ :}
   cols VEC:COUNT 1 > if
      plan where plan v d cols k alias SPREAD-IN-SQL +CONDITION exit
   then
   plan cols 0 VEC:AT @ k RECORD-SLOT {: sl:^ :}
   sl SLOT-KIND drop 0< if exit then
   plan sl alias where +GUARD
   plan NEW-SQL {: c:^ :}
   plan sl alias d DATA-SET-TERMS @ d c +MEMBER-HELD
   plan where c plan sl alias j SLOT-SQL NULLABLE:SOME
   NULLABLE:NONE +STRICT ;

\ Adds to where what limits the reader's parts from first on: +SPREAD-IN,
\ and +PART-SET of each VALUES PLAN-COLLECTED lists.
: +LIMITS ( ^plan ^reader str ^joins nullable<clause> n -- )
   {: plan rd:^ alias:str j:^ w:nullable<clause> first:n :}
   w MATCH nullable
      none OF exit ENDOF
      some OF ENDOF
   ;MATCH {: where:^ :}
   plan rd alias where first +SPREAD-IN
   plan PLAN-COLLECTED @ MATCH nullable none OF exit ENDOF some OF ENDOF
   ;MATCH {: es:^ :}
   es VEC:COUNT 0 ?do
      es i VEC:AT @ {: e:n :}
      plan TREE e NODE-K N-VALUES = if
         3 first ?do plan rd e i alias j where +PART-SET loop
      then
   loop ;

\ A list of the one reader, in the work arena.
: NEW-READERS ( ^plan ^reader -- ^VEC:vector<^reader> )
   {: plan rd:^ :}
   plan WORK-AL 0 [type] ^reader VEC:NEW {: rs:^ :}
   rd rs VEC:PUSH ! rs ;

\ The first reader the test holds of, else NULL-PTR.
: FIRST-READER ( ^plan ^VEC:vector<^reader> [ ^plan ^reader -- bool ]
      -- ^reader )
   {: plan rs:^ test :}
   rs VEC:COUNT 0 ?do
      rs i VEC:AT @ {: r:^ :}
      plan r test execute if r unloop exit then
   loop NULL-PTR ;

\ rs's readers of a source whose F's rows where c is true are wide: a row's
\ readers share `from`, so only keys, subjects and `follows` give d to them.
: SCOPE-READERS ( ^plan ^VEC:vector<^reader> str -- ^VEC:vector<^reader> )
   {: plan rs:^ wide:str :}
   plan WORK-AL 0 [type] ^reader VEC:NEW {: kept:^ :}
   rs VEC:COUNT 0 ?do
      rs i VEC:AT @ {: rd:^ :}
      plan rd READER-RECS @ 0 VEC:AT @ SOURCE@ SOURCE-ORIGIN @
      ORIGIN-UNSCOPED @ wide ONE-SQL? if rd kept VEC:PUSH ! then
   loop kept ;

: LISTS-NAME? ( ^VEC:vector<str> str -- bool )
   {: list:^ name:str :}
   list VEC:COUNT 0 ?do
      list i VEC:AT @ name STR:= if true unloop exit then
   loop false ;

\ Whether the reader's records read part k from one column of F that each
\ record's origin lists in `follows`.
: FOLLOWS? ( ^plan ^reader n -- bool )
   {: plan rd:^ k:n :}
   plan rd k ONE-SLOT? 0= if false exit then
   rd READER-RECS @ {: recs:^ :}
   plan recs 0 VEC:AT @ k RECORD-SLOT {: sl:^ :}
   sl SLOT-TERM? sl SLOT-LOOKUP? or if false exit then
   recs VEC:COUNT 0 ?do
      plan recs i VEC:AT @ SOURCE@ SOURCE-ORIGIN @ ORIGIN-FOLLOWS @
      sl SLOT-COL @ LISTS-NAME? 0= if false unloop exit then
   loop true ;

\ Whether a type match of the reader's triple is the `carries` key of a slot
\ that reads F's subject column or a column its `follows` lists, giving d.
: CARRIES-SCOPE? ( ^plan ^reader -- bool )
   {: plan rd:^ :}
   plan PLAN-TYPE-MATCHES @ MATCH nullable
      none OF false exit ENDOF
      some OF ENDOF
   ;MATCH {: list:^ :}
   rd READER-RECS @ 0 VEC:AT @ {: r:n :}
   list VEC:COUNT 0 ?do
      list i VEC:AT {: e:^ :}
      e TYPE-MATCH-TRIPLE @ rd READER-TRIPLE @ = if
         e TYPE-MATCH-PART @ {: k:n :}
         plan r k RECORD-SLOT SLOT-CARRIES @ NULLABLE:SOME? if
            k 0= if plan rd COLUMN-SUBJECT? else plan rd k FOLLOWS? then
            if true unloop exit then
         then
      then
   loop false ;

\ Whether the slot, unguarded, has a key that a key column of y's VALUES
\ data matches, y binding its variable always.
: SLOT-DATA-KEYED? ( ^plan ^slot ^binding -- bool )
   {: plan sl:^ y:^ :}
   sl SLOT-GUARD @ STR:LEN 0<> if false exit then
   y BINDING-ALWAYS? 0= if false exit then
   sl SLOT-KEY @ MATCH nullable
      none OF false ENDOF
      some OF {: key:^ :}
         plan sl SLOT-KIND drop key y DATA-KEY-IN NULLABLE:SOME?
      ENDOF
   ;MATCH ;

\ Whether no part of the reader before part k holds part k's variable.
: FIRST-HOLDER? ( ^plan ^reader n -- bool )
   {: plan rd:^ k:n :}
   plan rd k READER-PART VAR {: v:n :}
   k 0 ?do
      rd i READER-CLASS PART-VAR = if
         plan rd i READER-PART VAR v = if false unloop exit then
      then
   loop true ;

\ Whether part k of the reader, a variable no earlier part holds, is read
\ from one slot that SLOT-DATA-KEYED? holds of with its binding in scope.
: PART-DATA-KEYED? ( ^plan ^reader n ^VEC:vector<binding> -- bool )
   {: plan rd:^ k:n scope:^ :}
   rd k READER-CLASS PART-VAR <> if false exit then
   plan rd k ONE-SLOT? 0= if false exit then
   plan rd k FIRST-HOLDER? 0= if false exit then
   scope plan rd k READER-PART VAR FIND-VAR {: at:n :}
   at 0< if false exit then
   plan plan rd READER-RECS @ 0 VEC:AT @ k RECORD-SLOT
   scope at VEC:AT SLOT-DATA-KEYED? ;

\ Whether PART-DATA-KEYED? holds of a part of the row's first reader: its
\ parts meet the scope first, in order, by that key match, giving d to F's
\ rows where c is true; a later part or reader meets what they leave.
: DATA-KEYED? ( ^plan ^reader ^VEC:vector<binding> -- bool )
   {: plan rd:^ scope:^ :}
   scope NULL-PTR = if false exit then
   3 0 do
      plan rd i scope PART-DATA-KEYED? if true unloop exit then
   loop false ;

\ Whether part k of the reader, its subject or object, is read from one
\ column slot with no guard that gives its source's F a key: an `indexed`
\ subject, or an object column the `follows` of each record's origin lists.
: KEY-SLOT? ( ^plan ^reader n -- bool )
   {: plan rd:^ k:n :}
   plan rd k ONE-SLOT? 0= if false exit then
   plan rd READER-RECS @ 0 VEC:AT @ k RECORD-SLOT {: sl:^ :}
   sl SLOT-GUARD @ STR:LEN 0<> if false exit then
   k 0<> if plan rd k FOLLOWS? exit then
   sl SLOT-KIND drop -1 > sl SLOT-INDEXED? and ;

\ The constants a FILTER of the group, else for a keyed slot a VALUES joined
\ around it, holds the variable at the slot to, GROUP-IN's or JOINED-IN's
\ list; 0 for none.
: GIVEN-LIST ( ^plan ^slot n -- n )
   {: plan sl:^ node:n :}
   plan node sl SLOT-KIND drop GROUP-IN drop {: list:n :}
   list 0<> sl HAS-KEY? 0= or if list exit then
   plan node JOINED-IN ;

\ The comparison under u by which part k of the reader, KEY-SLOT?, is
\ given: a constant as +CONSTANT writes it, a variable's GIVEN-LIST as
\ +MEMBER-HELD writes it, else KEY-MEETING of the variable's binding in the
\ scope, unless it is NULL-PTR, and the part's occurrence under u; NULL-PTR
\ for none, a negated set and a list no unkeyed column takes.
: PART-KEY ( ^plan ^reader n ^VEC:vector<binding> -- ^rel )
   {: plan rd:^ k:n scope:^ :}
   rd k READER-PART {: node:n :}
   plan rd READER-RECS @ 0 VEC:AT @ k RECORD-SLOT {: sl:^ :}
   rd k READER-CLASS PART-VAR <> if
      plan TREE node NEGATED? if NULL-PTR exit then
      plan NEW-SQL {: v:^ :}
      plan node sl s" u" v +CONSTANT drop v exit
   then
   plan sl node GIVEN-LIST {: list:n :}
   list 0<> if
      sl HAS-KEY? 0= plan sl list TAKES-ANY? 0= and if NULL-PTR exit then
      plan NEW-SQL {: v:^ :}
      plan sl s" u" list NULL-PTR v +MEMBER-HELD v exit
   then
   scope NULL-PTR = if NULL-PTR exit then
   plan scope plan node VAR FIND-PLACE {: at:n :}
   at 0< if NULL-PTR exit then
   \ The occurrence's spread goes with it, as SCRATCH-SLOTS keeps one.
   plan WORK-AL 1 BINDINGS-IN {: occs:^ :}
   plan AL {: al:^ :} plan WORK-AL plan PLAN-AL !
   plan rd k s" u" NULL-PTR occs NULLABLE:NONE +PART-SQL
   al plan PLAN-AL !
   plan scope at VEC:AT occs 0 VEC:AT KEY-MEETING MATCH nullable
      none OF NULL-PTR ENDOF
      some OF ENDOF
   ;MATCH ;

\ The comparison under u that gives a read of the reader's `rows` F its key,
\ PART-KEY of its subject, else of its object, by the bindings of scope,
\ none where it is NULL-PTR; NULL-PTR where neither is KEY-SLOT? and given,
\ or the source has no `rows`.
: KEY-FENCE ( ^plan ^reader ^VEC:vector<binding> -- ^rel )
   {: plan rd:^ scope:^ :}
   plan rd READER-RECS @ 0 VEC:AT @ SOURCE@ SOURCE-ORIGIN @
   ORIGIN-ROWS @ STR:LEN 0= if NULL-PTR exit then
   plan rd 0 KEY-SLOT? if
      plan rd 0 scope PART-KEY dup NULL-PTR <> if exit then drop
   then
   plan rd 2 KEY-SLOT? if plan rd 2 scope PART-KEY exit then
   NULL-PTR ;

\ Whether part k of the reader is a constant +CONSTANT alone tests at one
\ column of F: no `!(...)`, pair side, guard or KEY-SLOT?, which may be the key.
: FENCE-CONSTANT? ( ^plan ^reader n -- bool )
   {: plan rd:^ k:n :}
   rd k READER-CLASS PART-VAR = if false exit then
   plan TREE rd k READER-PART NEGATED? if false exit then
   plan rd k ONE-SLOT? 0= if false exit then
   plan rd k PAIRED-PART? if false exit then
   k 1 <> if plan rd k KEY-SLOT? if false exit then then
   plan rd READER-RECS @ 0 VEC:AT @ k RECORD-SLOT {: sl:^ :}
   sl SLOT-GUARD @ STR:LEN 0<> if false exit then
   sl SLOT-KIND drop -1 > ;

\ key, KEY-FENCE's comparison for the readers of one read of F, and after it
\ each constant FENCE-CONSTANT? finds of theirs; NULL-PTR for none.
: FENCE-KEY ( ^plan ^VEC:vector<^reader> ^rel -- ^rel )
   {: plan rs:^ key:^ :}
   key NULL-PTR = if NULL-PTR exit then
   plan NEW-SQL {: v:^ :} v key +REL
   rs VEC:COUNT 0 ?do
      rs i VEC:AT @ {: rd:^ :}
      rd READER-RECS @ 0 VEC:AT @ {: rec:n :}
      3 0 do
         plan rd i FENCE-CONSTANT? if
            v s"  AND " +SQL
            plan rd i READER-PART plan rec i RECORD-SLOT s" u" v +CONSTANT
            drop
         then
      loop
   loop v ;

\ Writes into r the FROM item a row's readers read through, by key, FENCE-KEY's
\ comparison for them, unless it is NULL-PTR.
\ typed: a type read of its subject tests the row; held: a read with `scope`
\ in r binds its subject, or a column its `follows` lists; own as +READ-FROM.
: +TRIPLE-FROM
   ( ^plan ^VEC:vector<^reader> str ^joins ^relation bool bool bool ^rel -- )
   {: plan rs:^ alias:str j:^ r:^ held:bool typed:bool own:bool key:^ :}
   r RELATION-WHERE @ {: where:^ :}
   plan rs 0 VEC:AT @ READER-RECS @ 0 VEC:AT @ SOURCE@ {: src:^ :}
   typed if plan r src ROW-TEST-UNTESTED alias own key +READ-KEYED exit then
   src SOURCE-ORIGIN @ ORIGIN-UNSCOPED @ {: wide:str :}
   wide STR:LEN 0= if
      plan r src ROW-TEST-SCOPED alias own key +READ-KEYED exit
   then
   plan rs wide SCOPE-READERS {: ss:^ :}
   plan ss [: 2dup PINS-KEY? if 2drop true else CARRIES-SCOPE? then ;]
   FIRST-READER NULL-PTR <> if
      plan r src ROW-TEST-UNSCOPED alias own key +READ-KEYED exit
   then
   plan ss [: KEYED-IN-SLOT nip nip NULLABLE:SOME? ;] FIRST-READER {: kr:^ :}
   kr NULL-PTR <> if
      plan r src ROW-TEST-UNSCOPED alias own key +READ-KEYED
      plan kr alias j where NULLABLE:SOME +SLOT-IN exit
   then
   plan rs 0 VEC:AT @ r RELATION-BINDINGS @ DATA-KEYED? if
      plan r src ROW-TEST-UNSCOPED alias own key +READ-KEYED exit
   then
   held if plan r src ROW-TEST-UNSCOPED alias own key +READ-KEYED exit then
   plan ss [: PINS-SUBJECT? ;] FIRST-READER {: sr:^ :}
   sr NULL-PTR = if
      plan r src ROW-TEST-SCOPED alias own key +READ-KEYED exit
   then
   plan r src ROW-TEST-UNSCOPED alias own key +READ-KEYED
   plan sr src where +SUBJECT-EXISTS ;

\ The row becomes the one the reader's records read under the alias for
\ its subject, by their unique subject slot.
: ROW! ( ^plan ^reader str ^subject-row -- )
   {: plan rd:^ alias:str row:^ :}
   plan rd READER-RECS @ 0 VEC:AT @ SOURCE@ {: src:^ :}
   rd 0 READER-PART {: node:n :}
   node row SUBJECT-ROW-NODE !
   plan TREE node VARIABLE-NUMBER row SUBJECT-ROW-NUMBER !
   src SOURCE-ORIGIN @ ORIGIN-FROM @ row SUBJECT-ROW-FROM !
   src SOURCE-S @ row SUBJECT-ROW-SLOT !
   alias row SUBJECT-ROW-ALIAS !  false row SUBJECT-ROW-MAYBE !
   false row SUBJECT-ROW-KEYED !
   NULLABLE:NONE row SUBJECT-ROW-KEYS !
   NULLABLE:NONE row SUBJECT-ROW-PAIRS ! ;

\ Whether the row is the source's by its subject slot, its node aside.
: ROW-SOURCE? ( ^subject-row ^source -- bool )
   {: row:^ src:^ :}
   row SUBJECT-ROW-FROM @ src SOURCE-ORIGIN @ ORIGIN-FROM @ ONE-SQL?
   0= if false exit then
   row SUBJECT-ROW-SLOT @ src SOURCE-S @ SAME-SLOT? ;

\ Whether the row is the node's, given the node's VARIABLE-NUMBER.
: ROW-FOR? ( ^syntax n n ^subject-row -- bool )
   {: state node:n number:n row:^ :}
   row SUBJECT-ROW-NUMBER @ number <> if false exit then
   number 0<> if true exit then
   state node row SUBJECT-ROW-NODE @ SAME-NODE? ;

\ The group's row the reader's records read for its subject, else -1; a
\ maybe row only where maybe: a joined triple tests no `notnull` slot for
\ NULL.
: FIND-ROW ( ^plan ^reader ^relation bool -- n )
   {: plan rd:^ group:^ maybe:bool :}
   plan rd UNIQUE-SUBJECT? 0= if -1 exit then
   rd 0 READER-PART {: node:n :}
   plan rd READER-RECS @ 0 VEC:AT @ SOURCE@ {: src:^ :}
   group RELATION-ROWS @ MATCH nullable none OF -1 exit ENDOF some OF ENDOF
   ;MATCH {: rows:^ :}
   plan TREE {: state :} state node VARIABLE-NUMBER {: number:n :}
   rows VEC:COUNT 0 ?do
      rows i VEC:AT {: row:^ :}
      row SUBJECT-ROW-MAYBE @ 0= maybe or if
         state node number row ROW-FOR? if
            row src ROW-SOURCE? if i unloop exit then
         then
      then
   loop -1 ;

\ The group's rows, made at the first kept.
: ROWS ( ^plan ^relation -- ^VEC:vector<subject-row> )
   {: plan group:^ :}
   group RELATION-ROWS @ MATCH nullable
      none OF
         plan AL 0 [type] subject-row VEC:NEW
         dup NULLABLE:SOME group RELATION-ROWS !
      ENDOF
      some OF ENDOF
   ;MATCH ;

\ Whether record r reads a `lookup` at part k.
: LOOKUP-AT? ( ^plan n n -- bool )
   RECORD-SLOT SLOT-KEY @ LOOKUP-OF NULLABLE:SOME? ;

\ Whether a record of the reader reads a `lookup`; a subject has none.
: LOOKUP-READER? ( ^plan ^reader -- bool )
   {: plan rd:^ :}
   rd READER-RECS @ {: recs:^ :}
   recs VEC:COUNT 0 ?do
      recs i VEC:AT @ {: r:n :}
      plan r 1 LOOKUP-AT? plan r 2 LOOKUP-AT? or if
         true unloop exit
      then
   loop false ;

\ Whether a record of one of the readers reads a `lookup`.
: LOOKUP-READERS? ( ^plan ^VEC:vector<^reader> -- bool )
   {: plan rs:^ :}
   rs VEC:COUNT 0 ?do
      plan rs i VEC:AT @ LOOKUP-READER? if true unloop exit then
   loop false ;

\ Joins into r through the keys, in the work arena.
: JOINS-OF ( ^plan ^relation ^VEC:vector<key-join> -- ^joins )
   {: plan r:^ keys:^ :}
   plan WORK-AL [type] joins ALLOC:NEW {: j:^ :}
   r j JOINS-FROM ! keys j JOINS-KEYS ! false j JOINS-KEYED ! j ;

\ The keys joined into the FROM item the kept row is read under, made at
\ the first ask by the statement's allocator, as they outlive a region.
: ROW-KEYS ( ^plan ^subject-row -- ^VEC:vector<key-join> )
   {: plan row:^ :}
   row SUBJECT-ROW-KEYS @ MATCH nullable
      none OF
         plan PLAN-STATEMENT @ TEXTS-AL @ 0 [type] key-join VEC:NEW
         dup NULLABLE:SOME row SUBJECT-ROW-KEYS !
      ENDOF
      some OF ENDOF
   ;MATCH ;

\ Joins into r through the keys of its kept row, keyed where the row's FROM
\ item reads by key; NULL-PTR where lookup is false.
: JOINS-THROUGH ( ^plan ^relation ^subject-row bool -- ^joins )
   {: plan r:^ row:^ lookup:bool :}
   lookup 0= if NULL-PTR exit then
   plan r plan row ROW-KEYS JOINS-OF {: j:^ :}
   row SUBJECT-ROW-KEYED @ j JOINS-KEYED ! j ;

\ Joins into r with keys of their own; NULL-PTR where lookup is false.
: NEW-JOINS ( ^plan ^relation bool -- ^joins )
   {: plan r:^ lookup:bool :}
   lookup 0= if NULL-PTR exit then
   plan r plan WORK-AL 0 [type] key-join VEC:NEW JOINS-OF ;

\ Marks j keyed where key, FENCE-KEY's comparison, is not NULL-PTR; nothing
\ where j is NULL-PTR.
: JOINS-BY-KEY! ( ^joins ^rel -- )
   {: j:^ key:^ :}
   j NULL-PTR = if exit then
   key NULL-PTR <> j JOINS-KEYED ! ;

\ Keeps the row the reader's records read under the alias for its subject
\ when their subject slot is unique; answers the kept row, else NULL-PTR.
: KEEP-ROW ( ^plan ^reader str ^relation -- ^subject-row )
   {: plan rd:^ alias:str group:^ :}
   plan rd UNIQUE-SUBJECT? 0= if NULL-PTR exit then
   plan group ROWS VEC:PUSH {: row:^ :}
   plan rd alias row ROW!  false row SUBJECT-ROW-OUTER !  row ;

\ The joins the readers read the alias through: the kept row's, else
\ their own where the row is NULL-PTR.
: ROW-JOINS ( ^plan ^relation ^subject-row ^VEC:vector<^reader>
      -- ^joins )
   {: plan group:^ row:^ rs:^ :}
   plan rs LOOKUP-READERS? {: lookup:bool :}
   row NULL-PTR = if plan group lookup NEW-JOINS exit then
   plan group row lookup JOINS-THROUGH ;

\ The records of the item's live choices of its first description
\ source, listed at the first ask and kept beside its choices: a choice
\ dies only in NARROW, which ends before its group's fold asks.
: LIVE-RECS ( ^plan ^item -- nullable<VEC:vector<n>> )
   {: plan x:^ :}
   x ITEM-LISTED @ if x ITEM-LIVE @ exit then
   x ITEM-CHOICES @ {: cs:^ :}
   NULL-PTR cs VEC:COUNT 0 ?do
      cs i VEC:AT {: c:^ :}
      c CHOICE-ALIVE @ if drop plan c ORIGIN leave then
   loop {: origin:^ :}
   plan x origin LIVE-OF dup x ITEM-LIVE !  true x ITEM-LISTED ! ;

\ The records a join step reads the item by when it is a triple not folded
\ of one description source.
: JOINED-RECS ( ^plan ^item -- nullable<VEC:vector<n>> )
   {: plan x:^ :}
   x ITEM-FOLDED @ x JOINED-TRIPLE? 0= or if
      NULLABLE:NONE exit
   then
   plan x ORIGIN-COUNT 1 <> if NULLABLE:NONE exit then
   plan x LIVE-RECS ;

\ Adds the item to the readers when FIND-ROW finds the group's row k for
\ its records.
: +ROW-READER ( ^plan ^item n ^relation ^VEC:vector<^reader> -- )
   {: plan x:^ k:n group:^ rs:^ :}
   plan x JOINED-RECS MATCH nullable none OF exit ENDOF some OF ENDOF
   ;MATCH {: recs:^ :}
   plan x recs READER-OF {: rd:^ :}
   plan rd group false FIND-ROW k <> if exit then
   rd rs VEC:PUSH ! ;

\ The readers of the group's last kept row, each tied to it: rd, then each
\ later driver of its run whose subject is its variable; else rd alone.
: READERS ( ^plan ^VEC:vector<item> n n ^reader ^relation
      -- ^VEC:vector<^reader> )
   {: plan items:^ at:n to:n rd:^ group:^ :}
   plan rd NEW-READERS {: rs:^ :}
   plan rd UNIQUE-SUBJECT? 0= if rs exit then
   rd 0 READER-CLASS PART-VAR <> if rs exit then
   group RELATION-ROWS @ MATCH nullable none OF rs exit ENDOF some OF ENDOF
   ;MATCH {: rows:^ :}
   rows VEC:COUNT 1- {: k:n :}
   to at 1+ ?do plan items i VEC:AT k group rs +ROW-READER loop
   rows k VEC:AT NULLABLE:SOME {: tie:nullable<subject-row> :}
   rs VEC:COUNT 0 ?do tie rs i VEC:AT @ READER-ROW ! loop rs ;

\ A new pair of the row, its list made at the first.
: NEW-PAIR ( ^plan ^subject-row -- ^row-pair )
   {: plan row:^ :}
   row SUBJECT-ROW-PAIRS @ MATCH nullable
      none OF
         plan AL 0 [type] row-pair VEC:NEW
         dup NULLABLE:SOME row SUBJECT-ROW-PAIRS !
      ENDOF
      some OF ENDOF
   ;MATCH VEC:PUSH ;

\ Records in the row v's object at slot sl paired with the first key side on
\ its `pair`'s column: v's predicate, else a part of another of the readers.
: +VALUE-PAIR ( ^plan ^VEC:vector<^reader> ^reader ^slot ^subject-row -- )
   {: plan rs:^ v:^ sl:^ row:^ :}
   plan v 1 sl PAIR-KEY MATCH nullable
      none OF ENDOF
      some OF {: k:^ :} plan v 1 k v plan row NEW-PAIR PAIR! exit ENDOF
   ;MATCH
   rs VEC:COUNT 0 ?do
      rs i VEC:AT @ {: kr:^ :}
      kr v <> if
         3 0 do
            plan kr i sl PAIR-KEY MATCH nullable
               none OF ENDOF
               some OF {: k:^ :}
                  plan kr i k v plan row NEW-PAIR PAIR! unloop unloop exit
               ENDOF
            ;MATCH
         loop
      then
   loop ;

\ Records in the row, for each of its readers whose object a `pair` holds,
\ the pair +VALUE-PAIR finds; a row read once per outer row records none.
: PAIR-ROW ( ^plan ^VEC:vector<^reader> ^subject-row -- )
   {: plan rs:^ row:^ :}
   rs VEC:COUNT 0 ?do
      plan rs i VEC:AT @ CORRELATED? if
         true row SUBJECT-ROW-OUTER !  unloop exit
      then
   loop
   rs VEC:COUNT 0 ?do
      rs i VEC:AT @ {: v:^ :}
      plan v PAIR-VALUE MATCH nullable
         none OF ENDOF
         some OF {: sl:^ :} plan rs v sl row +VALUE-PAIR ENDOF
      ;MATCH
   loop ;

\ Whether the records read a source with `scope`.
: SCOPED? ( ^plan ^VEC:vector<n> -- bool )
   {: plan recs:^ :}
   plan recs 0 VEC:AT @ SOURCE@ SOURCE-ORIGIN @ ORIGIN-UNSCOPED @
   STR:LEN 0<> ;

\ Whether r's subjects hold the node.
: HELD-SUBJECT? ( ^plan n ^relation -- bool )
   {: plan node:n r:^ :}
   r RELATION-SUBJECTS @ MATCH nullable none OF false exit ENDOF some OF ENDOF
   ;MATCH {: vs:^ :}
   vs VEC:COUNT 0 ?do
      plan TREE vs i VEC:AT @ node SAME-NODE? if true unloop exit then
   loop false ;

\ Whether rd reads a source with `scope` at a subject column, its subject
\ a variable.
: SCOPED-COLUMN? ( ^plan ^reader -- bool )
   {: plan rd:^ :}
   plan rd READER-RECS @ SCOPED? 0= if false exit then
   plan rd COLUMN-SUBJECT? 0= if false exit then
   rd 0 READER-CLASS PART-VAR = ;

\ Whether a join step reads item x, a triple of a source with `scope`
\ whose subject is the node at a subject column, by a key PINS-KEY? or
\ KEYED-IN-SLOT finds, or where CARRIES-SCOPE? matches a type by its key.
: KEYED-SUBJECT? ( ^plan ^item n -- bool )
   {: plan x:^ node:n :}
   plan x JOINED-RECS MATCH nullable none OF false exit ENDOF some OF ENDOF
   ;MATCH {: recs:^ :}
   plan recs SCOPED? 0= if false exit then
   plan TREE x 0 ITEM-PART node SAME-NODE? 0= if false exit then
   plan x recs READER-OF {: rd:^ :}
   plan rd COLUMN-SUBJECT? 0= if false exit then
   plan rd PINS-KEY? if true exit then
   plan rd CARRIES-SCOPE? if true exit then
   plan rd KEYED-IN-SLOT nip nip NULLABLE:SOME? ;

\ Whether the reader's predicate or object is a variable r's subjects hold
\ at a column its records' origins list in `follows`.
: HELD-FOLLOWS? ( ^plan ^reader ^relation -- bool )
   {: plan rd:^ r:^ :}
   3 1 ?do
      rd i READER-CLASS PART-VAR = plan rd i FOLLOWS? and if
         plan rd i READER-PART r HELD-SUBJECT? if true unloop exit then
      then
   loop false ;

\ Whether rd reads a source with `scope` and r's subjects hold its variable at
\ a subject column or at a column its `follows` lists.
: HELD-READ? ( ^plan ^reader ^relation -- bool )
   {: plan rd:^ r:^ :}
   plan rd READER-RECS @ SCOPED? 0= if false exit then
   plan rd r HELD-FOLLOWS? if true exit then
   plan rd SCOPED-COLUMN? 0= if false exit then
   plan rd 0 READER-PART r HELD-SUBJECT? ;

\ Whether the item joins its group's first run: a joined item, a walk or
\ a narrowing.
: RUN-ITEM? ( ^item -- bool )
   {: it:^ :}
   it ITEM-KIND @ {: k:kind :}
   it JOINED-ITEM? k KIND-PATH-WALK KIND-EQ or k KIND-NARROWING KIND-EQ or ;

\ The index of the first item of item k's run.
: RUN-FIRST ( ^VEC:vector<item> n -- n )
   {: items:^ k:n :}
   k begin
      dup 0 > if items over 1- VEC:AT RUN-ITEM? else false then
   while 1- repeat ;

\ Whether the `carries` names ca's predicate and graph.
: SAME-CARRY? ( nullable<carry> ^carry -- bool )
   {: cb ca:^ :}
   cb MATCH nullable
      none OF false ENDOF
      some OF {: c:^ :}
         c CARRY-P @ ca CARRY-P @ STR:=
         c CARRY-GRAPH @ ca CARRY-GRAPH @ STR:= and
      ENDOF
   ;MATCH ;

\ Whether a type match moved into item x the `carries` key of a slot that
\ holds the node and names ca's predicate and graph.
: CARRIED-TYPE? ( ^plan ^item n ^carry -- bool )
   {: plan x:^ node:n ca:^ :}
   plan PLAN-TYPE-MATCHES @ MATCH nullable
      none OF false exit ENDOF
      some OF ENDOF
   ;MATCH {: list:^ :}
   plan x LIVE-RECS MATCH nullable
      none OF false exit ENDOF
      some OF ENDOF
   ;MATCH 0 VEC:AT @ {: r:n :}
   list VEC:COUNT 0 ?do
      list i VEC:AT {: e:^ :}
      e TYPE-MATCH-TRIPLE @ x ITEM-NODE @ = if
         e TYPE-MATCH-PART @ {: k:n :}
         plan TREE x k ITEM-PART node SAME-NODE?
         plan r k RECORD-SLOT SLOT-CARRIES @ ca SAME-CARRY? and
         if true unloop exit then
      then
   loop false ;

\ Whether a triple of rd's run matches a type of rd's subject by a `carries`
\ key naming the predicate and graph of the `carries` of rd's subject slot.
: TYPED-SCOPE? ( ^plan ^VEC:vector<item> n ^reader -- bool )
   {: plan items:^ at:n rd:^ :}
   plan rd READER-RECS @ 0 VEC:AT @ 0 RECORD-SLOT SLOT-CARRIES @
   MATCH nullable
      none OF false exit ENDOF
      some OF ENDOF
   ;MATCH {: ca:^ :}
   rd 0 READER-PART {: node:n :}
   items VEC:COUNT items at RUN-FIRST ?do
      items i VEC:AT {: x:^ :}
      x RUN-ITEM? 0= if false unloop exit then
      x JOINED-TRIPLE? if
         plan x node ca CARRIED-TYPE? if true unloop exit then
      then
   loop false ;

\ Whether item at, rd's pattern, is HELD-READ? of r or TYPED-SCOPE?, or a later
\ driver of its run before to reads its subject by key: READERS walks them.
: SCOPED-SUBJECT? ( ^plan ^VEC:vector<item> n n ^reader ^relation -- bool )
   {: plan items:^ at:n to:n rd:^ r:^ :}
   plan rd r HELD-READ? if true exit then
   plan rd SCOPED-COLUMN? 0= if false exit then
   plan items at rd TYPED-SCOPE? if true exit then
   rd 0 READER-PART {: node:n :}
   to at 1+ ?do
      plan items i VEC:AT node KEYED-SUBJECT? if true unloop exit then
   loop false ;

\ Whether the origin's `rows` c is the column or its `implies` lists it.
: IMPLIED? ( ^origin str -- bool )
   {: o:^ col:str :}
   o ORIGIN-WHERE @ col STR:= if true exit then
   o ORIGIN-IMPLIES @ col LISTS-NAME? ;

\ Whether a read of type source ty tests what a read of src would. One with
\ `scope` may leave d to the read it would prove.
: COVERS? ( ^source ^source -- bool )
   {: ty:^ src:^ :}
   ty TYPE-RECORD? 0= if false exit then
   ty SOURCE-ORIGIN @ src SOURCE-ORIGIN @ {: t:^ o:^ :}
   t ORIGIN-SCOPE @ STR:LEN 0<> if false exit then
   t ORIGIN-ROWS @ o ORIGIN-ROWS @ STR:= 0= if false exit then
   ty SOURCE-S @ SLOT-COL @ src SOURCE-S @ SLOT-COL @ STR:= 0= if
      false exit
   then
   t o ORIGIN-WHERE @ IMPLIED? 0= if false exit then
   o ORIGIN-SCOPE @ {: d:str :}
   d STR:LEN 0= if true exit then
   t d IMPLIED? ;

\ Whether each live choice of the item COVERS? src.
: COVERED-BY? ( ^plan ^item ^source -- bool )
   {: plan it:^ src:^ :}
   it ITEM-CHOICES @ {: cs:^ :}
   cs VEC:COUNT 0 ?do
      cs i VEC:AT {: c:^ :}
      c CHOICE-ALIVE @ if
         plan c CHOICE-SOURCE @ SOURCE@ src COVERS? 0= if
            false unloop exit
         then
      then
   loop true ;

\ Whether a live choice of the item reads a type from o's `from`, so that the
\ item may read the row a reader of o opens.
: TYPE-FROM? ( ^plan ^item ^origin -- bool )
   {: plan it:^ o:^ :}
   it ITEM-CHOICES @ {: cs:^ :}
   cs VEC:COUNT 0 ?do
      cs i VEC:AT {: c:^ :}
      c CHOICE-ALIVE @ if
         plan c CHOICE-SOURCE @ SOURCE@ {: src:^ :}
         src TYPE-RECORD?
         src SOURCE-ORIGIN @ ORIGIN-FROM @ o ORIGIN-FROM @ ONE-SQL? and if
            true unloop exit
         then
      then
   loop false ;

\ Whether a type read of the group tests rd's row for it. A type read that may
\ read that row, rd itself included, would leave it untested.
: TYPED-SUBJECT? ( ^plan ^VEC:vector<item> ^reader -- bool )
   {: plan items:^ rd:^ :}
   plan rd UNIQUE-SUBJECT? 0= if false exit then
   rd 0 READER-CLASS PART-VAR <> if false exit then
   rd 0 READER-PART {: node:n :}
   plan rd READER-RECS @ 0 VEC:AT @ SOURCE@ {: src:^ :}
   src SOURCE-ORIGIN @ {: o:^ :}
   o ORIGIN-ROWS @ STR:LEN 0= if false exit then
   plan TREE {: state :} state node VARIABLE-NUMBER {: number:n :}
   false items VEC:COUNT 0 ?do
      items i VEC:AT {: it:^ :}
      it JOINED-TRIPLE? if
         state node number it 0 ITEM-PART SAME-AS? if
            plan it o TYPE-FROM? if drop false unloop exit then
            plan it src COVERED-BY? or
         then
      then
   loop ;

\ r's subjects, made at the first.
: SUBJECTS ( ^plan ^relation -- ^VEC:vector<n> )
   {: plan r:^ :}
   r RELATION-SUBJECTS @ MATCH nullable
      none OF
         plan AL 0 [type] n VEC:NEW dup NULLABLE:SOME r RELATION-SUBJECTS !
      ENDOF
      some OF ENDOF
   ;MATCH ;

\ Adds rd's variable subject to r's subjects, once, where its records read
\ it at a subject column of a source with `scope`.
: +SUBJECT ( ^plan ^reader ^relation -- )
   {: plan rd:^ r:^ :}
   plan rd SCOPED-COLUMN? 0= if exit then
   rd 0 READER-PART {: node:n :}
   plan node r HELD-SUBJECT? if exit then
   node plan r SUBJECTS VEC:PUSH ! ;

\ SLOTS-SQL with AL the work arena's: the occurrences' spreads go with
\ the occurrences, and a caller copies each one it keeps.
: SCRATCH-SLOTS ( ^plan ^reader str ^joins ^VEC:vector<binding>
      nullable<clause> n -- )
   {: plan rd:^ alias:str j:^ occs:^ where:nullable<clause> first:n :}
   plan AL {: al:^ :} plan WORK-AL plan PLAN-AL !
   plan rd alias j occs where first SLOTS-SQL
   al plan PLAN-AL !
   plan rd alias j where first +LIMITS ;

\ The first part reader n of a row's readers reads: its opener alone reads
\ the subject.
: FIRST-PART ( n -- n ) 0= if 0 else 1 then ;

\ The variables a row's readers bind, always, with no value, in the work
\ arena.
: READ-VARIABLES ( ^plan ^VEC:vector<^reader> -- ^VEC:vector<binding> )
   {: plan rs:^ :}
   plan WORK-AL 0 BINDINGS-IN {: list:^ :}
   rs VEC:COUNT 0 ?do
      rs i VEC:AT @ {: rd:^ :}
      3 i FIRST-PART ?do
         rd i READER-CLASS PART-VAR = if
            list plan rd i READER-PART VAR GENERIC plan PLAN-EMPTY @ s" " BIND
         then
      loop
   loop list ;

\ r's occurrences met inside, made at the first.
: INSIDES ( ^plan ^relation -- ^VEC:vector<inside> )
   {: plan r:^ :}
   r RELATION-INSIDE @ MATCH nullable
      none OF
         plan AL 0 [type] inside VEC:NEW dup NULLABLE:SOME r RELATION-INSIDE !
      ENDOF
      some OF ENDOF
   ;MATCH ;

\ Notes in r that rd's occurrence n meets the value inside its FROM item.
: NOTE-INSIDE ( ^plan ^relation ^reader n ^rel -- )
   {: plan r:^ rd:^ n:n left:^ :}
   plan r INSIDES VEC:PUSH {: e:^ :}
   rd READER-TRIPLE @ e INSIDE-TRIPLE !  rd 2 READER-PART e INSIDE-OBJECT !
   n e INSIDE-PLACE !  left e INSIDE-LEFT ! ;

\ Whether r's FROM tests that rd's occurrence n meets the value.
: MET-INSIDE? ( ^relation ^reader n ^rel -- bool )
   {: r:^ rd:^ n:n left:^ :}
   r RELATION-INSIDE @ MATCH nullable none OF false exit ENDOF some OF ENDOF
   ;MATCH {: list:^ :}
   list VEC:COUNT 0 ?do
      list i VEC:AT {: e:^ :}
      e INSIDE-LEFT @ left =  e INSIDE-PLACE @ n = and
      e INSIDE-TRIPLE @ rd READER-TRIPLE @ = and
      e INSIDE-OBJECT @ rd 2 READER-PART = and if true unloop exit then
   loop false ;

\ INSIDE of each occurrence under the alias, from part first on, that r
\ binds already, noting in r each it takes; a gate's maybe value is a stand.
\ No clause or join is open yet: a value tests its own guard and reads its
\ `lookup` by a subquery.
: READ-INSIDE ( ^plan ^reader str n ^relation ^clause ^VEC:vector<gate> -- )
   {: plan rd:^ alias:str first:n r:^ strict:^ gates:^ :}
   plan WORK-AL rd first OCCURRENCES BINDINGS-IN {: occs:^ :}
   plan rd alias NULL-PTR occs NULLABLE:NONE first SCRATCH-SLOTS
   occs VEC:COUNT 0= if exit then
   r RELATION-BINDINGS @ {: scope:^ :}
   plan scope FINDER {: f :}
   occs VEC:COUNT 0 ?do
      occs i VEC:AT {: o:^ :}
      plan f scope o BINDING-VAR @ FIND-BY {: k:n :}
      k -1 > if
         scope k VEC:AT {: s:^ :}
         plan s o GATE-MEETING NULLABLE:SOME? if plan r s +VALUE-STAND then
         plan s o strict gates INSIDE if
            plan r rd i s BINDING-SQL @ NOTE-INSIDE
         then
      then
   loop ;

\ Drops what was read under the alias, none of it written: its rows read
\ lists no column.
: UNREAD ( ^plan str -- )
   ROWS-READ-OF MATCH nullable
      none OF ENDOF
      some OF {: r:^ :}
         NULLABLE:NONE r ROWS-READ-FIRST !  NULLABLE:NONE r ROWS-READ-LAST !
      ENDOF
   ;MATCH ;

\ The meetings of the readers' row under the alias with r's bindings that its
\ FROM item is to test, strict's and the gates answered, noted in r; no gate
\ and nothing noted or read where none of them is maybe.
: GATES ( ^plan ^VEC:vector<^reader> str ^relation ^clause
      -- ^VEC:vector<gate> )
   {: plan rs:^ alias:str r:^ strict:^ :}
   plan WORK-AL 0 [type] gate VEC:NEW {: gates:^ :}
   plan r RELATION-BINDINGS @ plan rs READ-VARIABLES GATED? 0= if gates exit then
   r RELATION-INSIDE @ LEN {: was:n :}
   rs VEC:COUNT 0 ?do
      plan rs i VEC:AT @ alias i FIRST-PART r strict gates READ-INSIDE
   loop
   gates VEC:COUNT 0= if
      plan r INSIDES was VEC:RESIZE-N plan alias UNREAD
   then gates ;

\ The row's readers' occurrences under the alias, in the work arena, from each
\ first part on; own takes their slot tests, guards, limits and meetings.
: OWN-SLOTS ( ^plan ^VEC:vector<^reader> str ^clause
      -- ^VEC:vector<binding> )
   {: plan rs:^ alias:str own:^ :}
   0 rs VEC:COUNT 0 ?do
      rs i VEC:AT @ i FIRST-PART OCCURRENCES +
   loop plan WORK-AL swap BINDINGS-IN {: occs:^ :}
   rs VEC:COUNT 0 ?do
      plan rs i VEC:AT @ alias NULL-PTR occs
      own NULLABLE:SOME i FIRST-PART SCRATCH-SLOTS
   loop occs ;

\ The FROM item +GATED's last branch reads for the row of readers rs under the
\ alias: item, or one copy of its rows cut by tests the group also makes.
defer ROW-LAST ( ^plan ^rel str ^VEC:vector<^reader> -- ^rel )

\ Joins into r, by +TRIPLE-FROM's rules and by key as it, the FROM item a
\ row's readers read through, which tests the meetings GATES finds.
: +ROW-FROM
   ( ^plan ^VEC:vector<^reader> str ^joins ^relation bool bool ^rel -- )
   {: plan rs:^ alias:str j:^ r:^ held:bool typed:bool key:^ :}
   r RELATION-WHERE @ {: where:^ :}
   plan plan WORK-AL CLAUSE-IN {: strict:^ :}
   plan rs alias r strict GATES {: gates:^ :}
   gates VEC:COUNT 0= if
      plan rs alias j r held typed false key +TRIPLE-FROM exit
   then
   \ +GATED writes the read once more for each gate.
   plan gates VEC:COUNT COUNT-READS
   r RELATION-FROM @ {: from:^ :}
   plan WORK-AL [type] relation ALLOC:NEW {: x:^ :}
   from REL-TEXTS @ NEW-REL where r RELATION-BINDINGS @ x INIT-RELATION
   \ A join through j would stand before the item it reads.
   plan rs alias NULL-PTR x held typed false key +TRIPLE-FROM
   x RELATION-FROM @ {: item:^ :}
   plan item alias rs ROW-LAST {: last:^ :}
   r s"  CROSS JOIN LATERAL " +JOIN 1 r +TABLES
   \ Whether the readers' variables are bound outside is not at hand here:
   \ the read is taken to meet no row.
   plan from item last alias strict gates false +GATED drop
   plan where strict +READS ;

\ Item at, rd's pattern over a description source's live records, and its
\ occurrences, in the work arena: it reads group's row k, else joins it,
\ under the alias the item keeps where it has one.
: SINGLE-SQL ( ^plan ^VEC:vector<item> n n ^reader n ^relation
      -- ^VEC:vector<binding> )
   {: plan items:^ at:n to:n rd:^ k:n group:^ :}
   group RELATION-WHERE @ {: where:^ :}
   group RELATION-ROWS @ MATCH nullable
      none OF ENDOF
      some OF {: rows:^ :}
         k -1 > if
            plan WORK-AL rd 1 OCCURRENCES BINDINGS-IN {: occs:^ :}
            rows k VEC:AT {: row:^ :}
            row NULLABLE:SOME rd READER-ROW !
            plan rd LOOKUP-READER? {: lookup:bool :}
            plan group row lookup JOINS-THROUGH {: j:^ :}
            plan rd row SUBJECT-ROW-ALIAS @ j occs where NULLABLE:SOME 1
            SCRATCH-SLOTS
            row SUBJECT-ROW-KEYED @ {: by:bool :}
            occs VEC:COUNT 0 ?do
               occs i VEC:AT {: o:^ :}
               by o BINDING-BY-KEY!
            loop occs exit
         then
      ENDOF
   ;MATCH
   plan WORK-AL rd 0 OCCURRENCES BINDINGS-IN {: occs:^ :}
   items at VEC:AT ITEM-ALIAS @ {: kept:str :}
   kept STR:LEN 0<> if kept
   else plan plan rd READER-RECS @ 0 VEC:AT @ SOURCE@ NEXT-READ-ALIAS then
   {: alias:str :}
   plan rd alias group KEEP-ROW {: row:^ :}
   plan items at to rd group SCOPED-SUBJECT? {: held:bool :}
   plan items rd TYPED-SUBJECT? {: typed:bool :}
   plan items at to rd group READERS {: rs:^ :}
   rd READER-ROW @ MATCH nullable
      none OF ENDOF
      some OF {: tied:^ :} plan rs tied PAIR-ROW ENDOF
   ;MATCH
   plan group row rs ROW-JOINS {: j:^ :}
   \ The readers share F and its alias; a key is whichever reader holds it.
   NULL-PTR rs VEC:COUNT 0 ?do
      drop plan rs i VEC:AT @ group RELATION-BINDINGS @ KEY-FENCE
      dup NULL-PTR <> if leave then
   loop {: found:^ :}
   plan rs found FENCE-KEY {: key:^ :}
   row NULL-PTR <> if key NULL-PTR <> row SUBJECT-ROW-KEYED ! then
   j key JOINS-BY-KEY!
   plan rs alias j group held typed key +ROW-FROM
   plan rd group +SUBJECT
   plan rd alias j occs where NULLABLE:SOME 0 SCRATCH-SLOTS
   key NULL-PTR <> if
      occs VEC:COUNT 0 ?do
         occs i VEC:AT {: o:^ :} true o BINDING-BY-KEY!
      loop
   then occs ;

\ col under u, NULL-PTR where col is empty.
: U-COLUMN ( ^plan str -- ^rel )
   {: plan col:str :}
   col STR:LEN 0= if NULL-PTR exit then
   plan NEW-SQL {: v:^ :}
   v s" u." +SQL v col +SQL v ;

\ The origin's `rows` c under u, NULL-PTR where it has none.
: ROWS-TEST ( ^plan ^origin -- ^rel ) ORIGIN-WHERE @ U-COLUMN ;

\ Adds c, the source's `rows` c by ROWS-TEST, to where under u, and d where
\ the source has `scope` and held is false: a held row's d is true.
: +ROWS-OK ( ^plan ^source ^rel nullable<clause> bool -- )
   {: plan src:^ c:^ w:nullable<clause> held:bool :}
   w MATCH nullable
      none OF exit ENDOF
      some OF ENDOF
   ;MATCH {: where:^ :}
   c NULL-PTR <> if plan where c +OWN-TEST then
   held if exit then
   plan src SOURCE-ORIGIN @ ORIGIN-SCOPE @ U-COLUMN {: d:^ :}
   d NULL-PTR <> if plan where d +OWN-TEST then ;

\ Writes the source's `rows` F as u into r, by the key under u unless it is
\ NULL-PTR, and c and its d by +ROWS-OK first in r's WHERE.
: +ROWS-FROM ( ^plan ^source ^rel ^relation bool ^rel -- )
   {: plan src:^ c:^ r:^ held:bool key:^ :}
   plan r src ROW-TEST-UNTESTED s" u" false key +READ-KEYED
   plan src c r RELATION-WHERE @ NULLABLE:SOME held +ROWS-OK ;

\ The triple's reader over recs, item it's unless it is NULL-PTR.
: BRANCH-READER ( ^plan n ^item ^VEC:vector<n> -- ^reader )
   {: plan triple:n it:^ recs:^ :}
   it NULL-PTR <> if plan it recs READER-OF
   else plan triple recs NEW-READER then ;

\ Whether rd, a branch reader of union item it, reads rows the relation its
\ step joins it to holds in scope; false for no item and outside that step.
: BRANCH-HELD? ( ^plan ^item ^reader -- bool )
   {: plan it:^ rd:^ :}
   it NULL-PTR = if false exit then
   it ITEM-GROUP @ MATCH nullable none OF false exit ENDOF some OF ENDOF
   ;MATCH {: g:^ :}
   plan rd g HELD-READ? ;

\ Branch r, its own relation, of the triple over one source's records, room
\ for n more bindings; rows: `rows` F, keyed IN matched. A key KEY-FENCE
\ finds by a constant or a list is read in F's fence, in place of F.
: SOURCE-BRANCH
   ( ^plan n ^item ^VEC:vector<n> ^relation bool ^rel n -- )
   {: plan triple:n it:^ recs:^ r:^ rows:bool c:^ more:n :}
   plan WORK-ARENA {: work:^ :}
   work ARENA:MARK {: mark:n :}
   \ Made inside the mark: its cut frees the reader's SLOTS-AT lists.
   plan triple it recs BRANCH-READER {: rd:^ :}
   plan it rd BRANCH-HELD? {: held:bool :}
   plan NEW-SQL plan NEW-CLAUSE {: from:^ where:^ :}
   from where r RESET-RELATION
   rows if NULL-PTR
   else plan r plan rd LOOKUP-READER? NEW-JOINS then {: j:^ :}
   where NULLABLE:SOME {: w:nullable<clause> :}
   plan plan rd NEW-READERS plan rd NULL-PTR KEY-FENCE FENCE-KEY {: key:^ :}
   j key JOINS-BY-KEY!
   rows if
      plan plan recs 0 VEC:AT @ SOURCE@ c r held key +ROWS-FROM
      plan rd s" u" j w +SLOT-IN
   else
      plan plan rd NEW-READERS s" u" j r held false true key +TRIPLE-FROM
   then
   \ Room for one occurrence of each part.
   plan WORK-AL 3 BINDINGS-IN {: occs:^ :}
   plan rd s" u" j occs w 0 SLOTS-SQL
   plan rd s" u" j w 0 +LIMITS
   plan occs w more JOINS r RELATION-BINDINGS !
   work mark ARENA:CUT ;

\ The bindings alone of the triple over one source's records, room for n
\ more.
: SOURCE-BINDINGS ( ^plan n ^item ^VEC:vector<n> n -- ^VEC:vector<binding> )
   {: plan triple:n it:^ recs:^ more:n :}
   plan WORK-ARENA {: work:^ :}
   work ARENA:MARK {: mark:n :}
   plan triple it recs BRANCH-READER {: rd:^ :}
   \ Room for one occurrence of each part.
   plan WORK-AL 3 BINDINGS-IN {: occs:^ :}
   plan rd s" u" NULL-PTR occs NULLABLE:NONE 0 SLOTS-SQL
   plan occs NULLABLE:NONE more JOINS
   work mark ARENA:CUT ;

\ Record k alone.
: RECORD ( ^plan n -- ^VEC:vector<n> )
   {: plan k:n :}
   plan AL 0 [type] n VEC:NEW {: recs:^ :} k recs VEC:PUSH ! recs ;

;package
